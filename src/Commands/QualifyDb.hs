{-# LANGUAGE ScopedTypeVariables #-}

module Commands.QualifyDb
  ( qualifyDbCmd
  ) where

import Collector.Core.Hash (Digest256 (..), hashRawBytes)
import Collector.Core.Model
  ( AccountAuthState (..)
  , ArchiveReason (..)
  , BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , ChatAccountRow (..)
  , ChatAccountSpec (..)
  , MessageRole (..)
  , RawCaptureKind (..)
  , RawObjectRow (..)
  , RawObjectSpec (..)
  , SyncRunOutcome (..)
  , mkMarkdownBlock
  )
import Collector.Core.Types (VendorId (..))
import Collector.Infra.Store.AccountRepo
  ( deleteAccount
  , finishSyncRun
  , getAccountByUid
  , listDueAccounts
  , listSyncRunsByAccount
  , recordAccountPollFailure
  , recordAccountPollOk
  , resetAccountAuth
  , resolveAccountSelector
  , setAccountLocator
  , startSyncRun
  , upsertAccount
  )
import Collector.Infra.Store.ConvRepo
  ( countConversationHeaderRevisions
  , listConversationOverviews
  , listMessageRevisions
  , loadConversation
  , loadConversationByUid
  , upsertConversation
  )
import Collector.Infra.Store.RawRepo
  ( findExistingRawObject
  , registerRawObject
  )
import Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)
import Collector.Infra.Store.Types
  ( MessageRevisionRow (..)
  , PersistedConversation (..)
  , PersistedMessage (..)
  , StoreError
  , SyncRunCounts (..)
  , SyncRunRow (..)
  , UpsertOutcome (..)
  , UpsertReport (..)
  , renderStoreError
  )
import qualified Control.Exception as Cexc
import Control.Monad (unless, when)
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import qualified DB.Opers as Dbo
import Data.Aeson (object, (.=))
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (addUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID4
import Hasql.Pool (Pool, use)
import Options.Cli (QualifyDbCliOpts (..))
import qualified Options.Runtime as Rto
import System.Directory (doesFileExist)
import System.Exit (exitFailure)

qualifyDbCmd :: QualifyDbCliOpts -> Rto.RunOptions -> IO ()
qualifyDbCmd cliOpts rtOpts = do
  putStrLn "@[qualify-db] starting COL-WD02-C live PostgreSQL transactional qualification..."
  eiResult <-
    Cexc.try $
      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool -> do
        when cliOpts.applySchemaQDO $ do
          let sqlPath = cliOpts.sqlFileQDO
          exists <- doesFileExist sqlPath
          unless exists (failQualify ("SQL DDL file not found: " <> T.pack sqlPath))
          ddlBytes <- BS.readFile sqlPath
          eiDdl <- use pool (Dbo.applyRawDdl ddlBytes)
          case eiDdl of
            Left err -> failQualify ("Failed applying DDL: " <> T.pack (show err))
            Right () -> putStrLn $ "@[qualify-db] applied schema script " <> sqlPath

        eiSnap <- use pool Dbo.inspectChatCatalog
        case eiSnap of
          Left err -> failQualify ("Catalog inspection error: " <> T.pack (show err))
          Right snap ->
            case verifyCatalogSnapshot snap of
              (firstIssue : rest) ->
                failQualify
                  ( "chat.* schema failed readiness check ("
                      <> T.pack (show (1 + length rest))
                      <> " issue(s)); re-run with --apply-schema. First: "
                      <> firstIssue
                  )
              [] -> pure ()

        runTransactionalSuite pool

  case (eiResult :: Either Cexc.SomeException ()) of
    Left ex -> failQualify ("Unhandled qualification exception: " <> T.pack (show ex))
    Right () -> pure ()

runTransactionalSuite :: Pool -> IO ()
runTransactionalSuite pool = do
  nonceUuid <- UUID4.nextRandom
  let suffix = T.take 8 (UUID.toText nonceUuid)
      testLabel = "wd02c-qualify-" <> suffix
      spec =
        ChatAccountSpec
          { casVendor = ProbeVendor
          , casLabel = testLabel
          , casProfileLocator = "127.0.0.1:9222"
          , casEntryUrl = "http://127.0.0.1:18885/chat"
          , casWirePattern = Just "/api/"
          , casDomSelector = "#chat-root"
          , casPollIntervalSec = 120
          , casTopKRecent = 10
          , casEnabled = True
          , casAccountMeta = object ["suite" .= ("COL-WD02-C" :: Text)]
          }

  acct <- mustStore (upsertAccount pool spec)
  Cexc.finally
    (exerciseAccountAndConversations pool acct testLabel suffix)
    ( do
        _ <- deleteAccount pool acct.carUid
        pure ()
    )

  mbAfterDelete <- mustStore (getAccountByUid pool acct.carUid)
  case mbAfterDelete of
    Just _ -> failQualify "Account still exists after deleteAccount"
    Nothing ->
      putStrLn
        "@[qualify-db] QUALIFICATION PASSED (COL-WD02-C): account registry, raw_object SHA-256 dedup, 8-msg non-alternating insert, idempotent touch, stream_completed delta, branch_switched archival, overview view, sync_run telemetry, and cascade cleanup verified."

exerciseAccountAndConversations :: Pool -> ChatAccountRow -> Text -> Text -> IO ()
exerciseAccountAndConversations pool acct testLabel suffix = do
  now <- getCurrentTime

  -- 1. Account selector resolution, locator update, and auth-required scheduling gate
  byUuid <- mustStore (resolveAccountSelector pool (UUID.toText acct.carEid))
  assertEq "account uid by UUID" byUuid.carUid acct.carUid

  byVendorLabel <- mustStore (resolveAccountSelector pool ("probe:" <> testLabel))
  assertEq "account uid by vendor:label" byVendorLabel.carUid acct.carUid

  updatedLoc <- mustStore (setAccountLocator pool acct.carUid "192.168.50.10:9222")
  assertEq "updated profile_locator" updatedLoc.carProfileLocator "192.168.50.10:9222"

  dueBefore <- mustStore (listDueAccounts pool now)
  assertBool "newly created account is due" (any (\a -> a.carUid == acct.carUid) dueBefore)

  mustStore (recordAccountPollFailure pool acct.carUid AcctAuthRequired "cloudflare_turnstile" now)
  dueWhilePaused <- mustStore (listDueAccounts pool (addUTCTime 3600 now))
  assertBool "auth_required account is excluded from due list" (all (\a -> a.carUid /= acct.carUid) dueWhilePaused)

  _ <- mustStore (resetAccountAuth pool acct.carUid)
  dueAfterReset <- mustStore (listDueAccounts pool (addUTCTime 3600 now))
  assertBool "reset-auth account returns to due list" (any (\a -> a.carUid == acct.carUid) dueAfterReset)

  -- 2. Raw capture ledger & SHA-256 deduplication lookup
  let rawBytes = "{\"frames\":[1,2,3]}" :: BS.ByteString
      rawDigest = hashRawBytes rawBytes
      threadId = "thread-wd02c-" <> suffix
      rawSpec =
        RawObjectSpec
          { rosAccountUid = acct.carUid
          , rosVendorThreadId = Just threadId
          , rosCaptureKind = CaptureNdjsonBundle
          , rosContentType = "application/x-ndjson"
          , rosS3Bucket = "fudd-ai-chats"
          , rosS3Key = "raw/probe/" <> suffix <> "/capture1.ndjson"
          , rosSha256 = rawDigest.unDigest256
          , rosByteSize = fromIntegral (BS.length rawBytes)
          }
  rawRow1 <- mustStore (registerRawObject pool rawSpec)
  mbFoundRaw <- mustStore (findExistingRawObject pool acct.carUid (Just threadId) rawDigest)
  assertEq "raw_object SHA-256 dedup lookup" (fmap (.rorUid) mbFoundRaw) (Just rawRow1.rorUid)

  rawRowDup <- mustStore (registerRawObject pool (rawSpec {rosS3Key = "raw/probe/" <> suffix <> "/other-key.ndjson"}))
  assertEq "registerRawObject idempotent by (account, thread, sha256)" rawRowDup.rorUid rawRow1.rorUid

  -- 3. Initial 8-message non-alternating conversation insert
  let mkMsg role vid complete blocks =
        CanonicalMessage
          { cmVendorMsgId = Just vid
          , cmVendorParentId = Nothing
          , cmRole = role
          , cmAuthorName = Nothing
          , cmRemoteCreatedAt = Just now
          , cmRemoteUpdatedAt = Just now
          , cmIsComplete = complete
          , cmBlocks = blocks
          , cmVendorMeta = object ["vid" .= vid]
          }
      richBlocks =
        [ CanonicalBlock BlockThinking Nothing (Just "Thinking") "Step 1: check constraints" (object [])
        , CanonicalBlock BlockArtifact (Just "haskell") (Just "Repo.hs") "module Repo where" (object ["v" .= (1 :: Int)])
        , mkMarkdownBlock "Synthesized answer with code artifact."
        ]
      initialMsgs =
        [ mkMsg RoleSystem "m0-sys" True [mkMarkdownBlock "System instruction"]
        , mkMsg RoleUser "m1-usr" True [mkMarkdownBlock "First user prompt"]
        , mkMsg RoleUser "m2-usr" True [mkMarkdownBlock "Second consecutive user prompt"]
        , mkMsg RoleAssistant "m3-ast-call" True [CanonicalBlock BlockToolCall Nothing (Just "query_db") "" (object ["table" .= ("chat.account" :: Text)])]
        , mkMsg RoleTool "m4-tool" True [CanonicalBlock BlockToolResult Nothing (Just "query_db") "rows=1" (object [])]
        , mkMsg RoleTool "m5-tool" True [CanonicalBlock BlockToolResult Nothing (Just "check_s3") "bucket=ok" (object [])]
        , mkMsg RoleAssistant "m6-ast" True richBlocks
        , mkMsg RoleUser "m7-usr-streaming" False [mkMarkdownBlock "Partial user/streamed turn..."]
        ]
      convV1 =
        CanonicalConversation
          { ccVendor = ProbeVendor
          , ccVendorThreadId = threadId
          , ccSourceUrl = "http://127.0.0.1:18885/chat/" <> threadId
          , ccTitle = "WD02-C Non-Alternating Qualification"
          , ccRemoteCreatedAt = Just now
          , ccRemoteUpdatedAt = Just now
          , ccActiveLeafVendorId = Just "m7-usr-streaming"
          , ccMessages = initialMsgs
          , ccConversationMeta = object ["rev" .= (1 :: Int)]
          }

  rep1 <- mustStore (upsertConversation pool acct.carUid (Just rawRow1.rorUid) convV1)
  assertEq "initial outcome" rep1.urOutcome ConvInserted
  assertEq "initial inserted messages" rep1.urInsertedMessages 8

  mbLoaded1 <- mustStore (loadConversation pool acct.carUid threadId)
  loaded1 <-
    case mbLoaded1 of
      Nothing -> failQualify "Failed loading newly inserted conversation"
      Just pc -> pure pc
  assertEq
    "persisted non-alternating role order"
    (map (\pm -> pm.pmMessage.cmRole) loaded1.pcMessages)
    [RoleSystem, RoleUser, RoleUser, RoleAssistant, RoleTool, RoleTool, RoleAssistant, RoleUser]
  assertEq "message 6 block count" (length ((loaded1.pcMessages !! 6).pmBlocks)) 3
  let origPrefixEids = map (.pmEid) (take 7 loaded1.pcMessages)

  -- 4. Idempotent re-sync of unchanged content
  rep2 <- mustStore (upsertConversation pool acct.carUid (Just rawRow1.rorUid) convV1)
  assertEq "unchanged re-sync outcome" rep2.urOutcome ConvUnchanged
  assertEq "unchanged kept prefix" rep2.urKeptPrefixCount 8
  assertEq "unchanged inserted count" rep2.urInsertedMessages 0
  assertEq "unchanged archived count" rep2.urArchivedMessages 0

  -- 5. Stream completion at index 7 + appended assistant reply at index 8
  let msgsV2 =
        take 7 initialMsgs
          <> [ mkMsg RoleUser "m7-usr-streaming" True [mkMarkdownBlock "Completed trailing user prompt!"]
             , mkMsg RoleAssistant "m8-ast-reply" True [mkMarkdownBlock "Assistant follow-up at index 8."]
             ]
      convV2 =
        convV1
          { ccActiveLeafVendorId = Just "m8-ast-reply"
          , ccMessages = msgsV2
          }
  rep3 <- mustStore (upsertConversation pool acct.carUid (Just rawRow1.rorUid) convV2)
  assertEq "stream completion outcome" rep3.urOutcome ConvUpdated
  assertEq "stream completion kept prefix (0..6)" rep3.urKeptPrefixCount 7
  assertEq "stream completion archived count (idx 7)" rep3.urArchivedMessages 1
  assertEq "stream completion inserted count (idx 7..8)" rep3.urInsertedMessages 2
  assertEq "stream completion total messages" rep3.urTotalMessages 9

  mbLoaded2 <- mustStore (loadConversationByUid pool rep1.urConversationUid)
  loaded2 <-
    case mbLoaded2 of
      Nothing -> failQualify "Failed reloading updated conversation"
      Just pc -> pure pc
  assertEq
    "unchanged prefix messages 0..6 preserved exact EIDs"
    (map (.pmEid) (take 7 loaded2.pcMessages))
    origPrefixEids

  revsAfterStream <- mustStore (listMessageRevisions pool rep1.urConversationUid)
  case revsAfterStream of
    [singleRev] ->
      assertEq "archive reason is stream_completed" singleRev.mrrArchiveReason ReasonStreamCompleted
    other ->
      failQualify ("Expected 1 message revision after stream completion, got " <> T.pack (show (length other)))

  -- 6. Mid-conversation branch switch at index 2 (indices 0..1 kept, 2..8 archived)
  let msgsV3 =
        take 2 initialMsgs
          <> [ mkMsg RoleUser "m2-branch-b" True [mkMarkdownBlock "Edited prompt on new branch B"]
             , mkMsg RoleAssistant "m3-branch-b" True [mkMarkdownBlock "New branch B assistant response"]
             , mkMsg RoleUser "m4-branch-b" True [mkMarkdownBlock "Follow-up on branch B"]
             ]
      convV3 =
        convV1
          { ccTitle = "WD02-C Branched Title"
          , ccActiveLeafVendorId = Just "m4-branch-b"
          , ccMessages = msgsV3
          }
  rep4 <- mustStore (upsertConversation pool acct.carUid (Just rawRow1.rorUid) convV3)
  assertEq "branch switch outcome" rep4.urOutcome ConvUpdated
  assertEq "branch switch kept prefix (0..1)" rep4.urKeptPrefixCount 2
  assertEq "branch switch archived count (old 2..8 = 7)" rep4.urArchivedMessages 7
  assertEq "branch switch inserted count (new 2..4 = 3)" rep4.urInsertedMessages 3
  assertEq "branch switch total messages" rep4.urTotalMessages 5

  revsAfterBranch <- mustStore (listMessageRevisions pool rep1.urConversationUid)
  assertEq "total archived message revisions (1 + 7 = 8)" (length revsAfterBranch) 8
  case reverse revsAfterBranch of
    (latestRev : _) ->
      assertEq "latest archive reason is branch_switched" latestRev.mrrArchiveReason ReasonBranchSwitched
    [] ->
      failQualify "Expected non-empty revision list after branch switch"

  hdrRevCount <- mustStore (countConversationHeaderRevisions pool rep1.urConversationUid)
  assertEq "conversation_previous header revision count" hdrRevCount 2

  overviews <- mustStore (listConversationOverviews pool (Just acct.carUid))
  assertEq "v_conversation_overview count for test account" (length overviews) 1

  -- 7. Sync run ledger telemetry
  runUid <- mustStore (startSyncRun pool acct.carUid now)
  mustStore
    ( finishSyncRun
        pool
        runUid
        (addUTCTime 2 now)
        OutcomeOk
        (SyncRunCounts {srcDiscovered = 3, srcSkipped = 1, srcInserted = 1, srcUpdated = 1})
        Nothing
    )
  mustStore (recordAccountPollOk pool acct.carUid (addUTCTime 2 now))
  runs <- mustStore (listSyncRunsByAccount pool acct.carUid 10)
  case runs of
    [singleRun] ->
      assertEq "sync_run outcome" singleRun.srrOutcome OutcomeOk
    other ->
      failQualify ("Expected 1 sync_run row, got " <> T.pack (show (length other)))

mustStore :: IO (Either StoreError a) -> IO a
mustStore act = do
  ei <- act
  case ei of
    Left err -> failQualify (renderStoreError err)
    Right val -> pure val

assertEq :: (Eq a, Show a) => Text -> a -> a -> IO ()
assertEq label actual expected =
  unless (actual == expected) $
    failQualify
      ( "Assertion failed ("
          <> label
          <> "): expected "
          <> T.pack (show expected)
          <> ", got "
          <> T.pack (show actual)
      )

assertBool :: Text -> Bool -> IO ()
assertBool label cond =
  unless cond $
    failQualify ("Assertion failed: " <> label)

failQualify :: Text -> IO a
failQualify msg = do
  putStrLn $ "@[qualify-db] QUALIFICATION FAILED: " <> T.unpack msg
  exitFailure
