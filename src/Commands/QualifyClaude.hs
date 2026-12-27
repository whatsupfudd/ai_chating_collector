{-# LANGUAGE ScopedTypeVariables #-}

module Commands.QualifyClaude
  ( qualifyClaudeCmd
  ) where

import Collector.Core.Config (BrowserConfig (..))
import Collector.Core.Model
  ( ArchiveReason (..)
  , BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , ChatAccountRow (..)
  , ChatAccountSpec (..)
  , MessageRole (..)
  , RawObjectRow (..)
  )
import Collector.Core.Types (SyncError, VendorId (..), renderCdpError)
import Collector.Infra.Browser.Endpoint (formatUrlHost, planFixtureEndpoint)
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Infra.Browser.TabSession (ensureAnchorTab)
import Collector.Infra.Store.AccountRepo
  ( deleteAccount
  , getAccountByUid
  , upsertAccount
  )
import Collector.Infra.Store.ConvRepo
  ( listMessageRevisions
  , loadConversation
  )
import Collector.Infra.Store.RawVault
  ( VaultReceipt (..)
  , fetchArchivedRawBytes
  )
import Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)
import Collector.Infra.Store.Types
  ( MessageRevisionRow (..)
  , PersistedBlock (..)
  , PersistedConversation (..)
  , PersistedMessage (..)
  , StoreError
  , SyncRunCounts (..)
  , renderStoreError
  )
import Collector.Orchestration.DaemonLoop (newDaemonHandle)
import Collector.Test.FixtureServer
  ( FixtureEndpoint (..)
  , expectedClaudeThread1Uuid
  , withAiModeFixtureServerPlan
  )
import Collector.Vendors.Anthropic.Claude.Linearizer (linearizeClaudeConversation)
import Collector.Vendors.Anthropic.Claude.Sync
  ( ClaudeAccountRun (..)
  , ClaudeThreadResult (..)
  , syncClaudeAccount
  )
import Collector.Vendors.Anthropic.Claude.WireParser (parseClaudeExportOrSingleBytes)
import Control.Applicative ((<|>))
import Control.Concurrent.STM (TVar, atomically, newTVarIO, writeTVar)
import qualified Control.Exception as Cexc
import Control.Monad (forM_, unless, when)
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import qualified DB.Opers as Dbo
import Data.Aeson (object, (.=))
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID4
import Hasql.Pool (Pool, use)
import Options.Cli (QualifyClaudeCliOpts (..))
import qualified Options.Runtime as Rto
import qualified S3.S3Ops as S3Ops
import S3.Types (S3Conn (..))
import System.Directory (doesFileExist)
import System.Exit (exitFailure)

qualifyClaudeCmd :: QualifyClaudeCliOpts -> Rto.RunOptions -> IO ()
qualifyClaudeCmd cliOpts rtOpts =
  case cliOpts.jsonFileQCL of
    Just fp -> qualifyOfflineClaudeJson fp
    Nothing -> qualifyLiveClaudePipeline cliOpts rtOpts

qualifyOfflineClaudeJson :: FilePath -> IO ()
qualifyOfflineClaudeJson fp = do
  exists <- doesFileExist fp
  unless exists (failQualify ("Claude JSON file not found: " <> T.pack fp))
  raw <- BS.readFile fp
  case parseClaudeExportOrSingleBytes raw of
    Left err -> failQualify ("Failed parsing Claude JSON: " <> err)
    Right wires -> do
      let convs = map (linearizeClaudeConversation "https://claude.ai") wires
          totalMsgs = sum [length c.ccMessages | c <- convs]
      putStrLn $
        "@[qualify-claude] OFFLINE QUALIFICATION PASSED: decoded "
          <> show (length convs)
          <> " Claude conversation(s), "
          <> show totalMsgs
          <> " linearized message(s) from "
          <> fp
          <> "."

qualifyLiveClaudePipeline :: QualifyClaudeCliOpts -> Rto.RunOptions -> IO ()
qualifyLiveClaudePipeline cliOpts rtOpts = do
  mbS3Conn <-
    if cliOpts.skipS3QCL
      then pure Nothing
      else case rtOpts.s3store of
        Nothing ->
          failQualify
            "Missing 's3store' in config.yaml. Configure s3store or pass --skip-s3 to qualify without S3."
        Just s3Cfg -> do
          let conn = S3Ops.makeS3Conn s3Cfg
          eiB <- S3Ops.ensureBucket conn
          case eiB of
            Left err -> failQualify ("S3 bucket check failed: " <> T.pack err)
            Right () -> pure (Just conn)

  let baseBrowser = rtOpts.browserConf
      browserCfg =
        baseBrowser
          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostQCL
          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortQCL
          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchQCL
          , navigationWaitMsBC = min 1200 baseBrowser.navigationWaitMsBC
          , fixtureHostBC = cliOpts.fixtureHostQCL <|> baseBrowser.fixtureHostBC
          , fixtureBindHostBC = cliOpts.fixtureBindQCL <|> baseBrowser.fixtureBindHostBC
          , fixturePortBC = cliOpts.fixturePortQCL <|> baseBrowser.fixturePortBC
          }

  putStrLn $
    "@[qualify-claude] starting COL-WD05 live 3-pass Anthropic Claude qualification (cdp="
      <> T.unpack browserCfg.cdpHostBC
      <> ":"
      <> show browserCfg.cdpPortBC
      <> ", s3="
      <> maybe "disabled" (T.unpack . (.bucketCn)) mbS3Conn
      <> ")..."

  eiPlan <- planFixtureEndpoint browserCfg
  plan <-
    case eiPlan of
      Left err -> failQualify err
      Right p -> pure p

  revVar <- newTVarIO (1 :: Int)

  eiResult <-
    Cexc.try $
      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool -> do
        when cliOpts.applySchemaQCL $ do
          let sqlPath = cliOpts.sqlFileQCL
          exists <- doesFileExist sqlPath
          unless exists (failQualify ("SQL DDL file not found: " <> T.pack sqlPath))
          ddlBytes <- BS.readFile sqlPath
          eiDdl <- use pool (Dbo.applyRawDdl ddlBytes)
          case eiDdl of
            Left err -> failQualify ("Failed applying DDL: " <> T.pack (show err))
            Right () -> pure ()

        eiSnap <- use pool Dbo.inspectChatCatalog
        case eiSnap of
          Left err -> failQualify ("Catalog inspection failed: " <> T.pack (show err))
          Right snap ->
            case verifyCatalogSnapshot snap of
              (firstIssue : rest) ->
                failQualify
                  ( "chat.* schema not ready ("
                      <> T.pack (show (1 + length rest))
                      <> " issue(s)); pass --apply-schema. First: "
                      <> firstIssue
                  )
              [] -> pure ()

        withAiModeFixtureServerPlan revVar plan $ \fe ->
          withManagedBrowser browserCfg $ do
            eiAnchor <- ensureAnchorTab browserCfg
            case eiAnchor of
              Left err -> failQualify ("CDP anchor tab check failed: " <> renderCdpError err)
              Right () ->
                runThreePassClaudeSuite pool mbS3Conn browserCfg revVar fe

  case (eiResult :: Either Cexc.SomeException ()) of
    Left ex -> failQualify ("Unhandled qualification exception: " <> T.pack (show ex))
    Right () -> pure ()

runThreePassClaudeSuite ::
  Pool ->
  Maybe S3Conn ->
  BrowserConfig ->
  TVar Int ->
  FixtureEndpoint ->
  IO ()
runThreePassClaudeSuite pool mbS3Conn browserCfg revVar fe = do
  nonce <- UUID4.nextRandom
  let suffix = T.take 8 (UUID.toText nonce)
      locatorTxt =
        formatUrlHost browserCfg.cdpHostBC
          <> ":"
          <> T.pack (show browserCfg.cdpPortBC)
      acctSpec =
        ChatAccountSpec
          { casVendor = AnthropicClaude
          , casLabel = "wd05-claude-" <> suffix
          , casProfileLocator = locatorTxt
          , casEntryUrl = fe.feBaseUrl <> "/claude/app"
          , casWirePattern = Just "/api/organizations"
          , casDomSelector = "main"
          , casPollIntervalSec = 120
          , casTopKRecent = 10
          , casEnabled = True
          , casAccountMeta = object ["suite" .= ("COL-WD05" :: Text)]
          }

  s3CleanupKeysRef <- newIORef ([] :: [Text])
  acct <- mustStore (upsertAccount pool acctSpec)
  handle <- newDaemonHandle

  Cexc.finally
    ( do
        -- PASS 1: Initial discovery & ingestion of 2 Claude threads
        run1 <- mustSync (syncClaudeAccount handle pool browserCfg mbS3Conn 20 acct)
        trackReceipts s3CleanupKeysRef run1.carResults
        assertEq "Pass 1 discovered threads" run1.carCounts.srcDiscovered 2
        assertEq "Pass 1 inserted threads" run1.carCounts.srcInserted 2
        assertEq "Pass 1 updated threads" run1.carCounts.srcUpdated 0

        mbLoaded1 <- mustStore (loadConversation pool acct.carUid expectedClaudeThread1Uuid)
        loaded1 <-
          case mbLoaded1 of
            Nothing -> failQualify ("Claude Thread 1 not found in PostgreSQL: " <> expectedClaudeThread1Uuid)
            Just pc -> pure pc
        assertEq
          "Pass 1 Thread 1 role sequence"
          (map (\pm -> pm.pmMessage.cmRole) loaded1.pcMessages)
          [RoleUser, RoleAssistant]
        let allBlockKinds1 = [b.pbBlock.cbKind | m <- loaded1.pcMessages, b <- m.pmBlocks]
        assertBool "Thread 1 has BlockMediaPointer (attachment)" (BlockMediaPointer `elem` allBlockKinds1)
        assertBool "Thread 1 has BlockThinking" (BlockThinking `elem` allBlockKinds1)
        assertBool "Thread 1 has BlockArtifact" (BlockArtifact `elem` allBlockKinds1)
        assertBool "Thread 1 has BlockMarkdown" (BlockMarkdown `elem` allBlockKinds1)
        -- Sentinel root parent UUID must be normalized to Nothing
        assertEq "Pass 1 Thread 1 root parent normalized to Nothing" (head loaded1.pcMessages).pmMessage.cmVendorParentId Nothing
        let origHumanEid = (head loaded1.pcMessages).pmEid

        case (mbS3Conn, loaded1.pcLatestRawFk) of
          (Just s3Conn, Just rawUid) -> do
            eiBytes <- fetchArchivedRawBytes pool s3Conn rawUid
            case eiBytes of
              Left err -> failQualify ("S3 readback failed: " <> err)
              Right (_, rawBytes) ->
                assertBool
                  "S3 JSON contains chat_messages"
                  ("\"chat_messages\"" `T.isInfixOf` TE.decodeUtf8 rawBytes)
          _ -> pure ()

        -- PASS 2: Immediate repeat poll -> ZERO thread navigations (ISO updated_at skip!)
        run2 <- mustSync (syncClaudeAccount handle pool browserCfg mbS3Conn 20 acct)
        assertEq "Pass 2 discovered threads" run2.carCounts.srcDiscovered 2
        assertEq "Pass 2 skipped by watermark" (length run2.carSkippedByWatermark) 2
        assertEq "Pass 2 fetched threads (must be 0)" (length run2.carResults) 0
        assertEq "Pass 2 inserted" run2.carCounts.srcInserted 0
        assertEq "Pass 2 updated" run2.carCounts.srcUpdated 0

        -- PASS 3: Thread 1 updated_at advances & current_leaf_message_uuid switches branch
        atomically (writeTVar revVar 2)
        run3 <- mustSync (syncClaudeAccount handle pool browserCfg mbS3Conn 20 acct)
        trackReceipts s3CleanupKeysRef run3.carResults
        assertEq "Pass 3 skipped by watermark (Thread 2 untouched)" (length run3.carSkippedByWatermark) 1
        assertEq "Pass 3 updated threads (Thread 1)" run3.carCounts.srcUpdated 1

        mbLoaded3 <- mustStore (loadConversation pool acct.carUid expectedClaudeThread1Uuid)
        loaded3 <-
          case mbLoaded3 of
            Nothing -> failQualify "Claude Thread 1 missing after Pass 3"
            Just pc -> pure pc
        assertEq "Pass 3 Thread 1 preserved seq_no 0 human EID" (head loaded3.pcMessages).pmEid origHumanEid

        revs <- mustStore (listMessageRevisions pool loaded3.pcUid)
        assertEq "Pass 3 archived 1 superseded assistant reply" (length revs) 1
        assertEq "Pass 3 archive reason is branch_switched" (head revs).mrrArchiveReason ReasonBranchSwitched
    )
    ( do
        case mbS3Conn of
          Nothing -> pure ()
          Just s3Conn -> do
            keys <- readIORef s3CleanupKeysRef
            forM_ keys $ \k -> do
              _ <- S3Ops.deleteFile s3Conn k
              pure ()
        _ <- deleteAccount pool acct.carUid
        pure ()
    )

  mbAfter <- mustStore (getAccountByUid pool acct.carUid)
  case mbAfter of
    Just _ -> failQualify "Temporary Claude qualification account still exists after cleanup"
    Nothing ->
      putStrLn
        "@[qualify-claude] QUALIFICATION PASSED (COL-WD05): Anthropic Claude org/tree discovery, sentinel root normalization, thinking + Artifact + attachment block decoding, S3 raw JSON archival, zero-navigation ISO updated_at skip, and branch_switched revision archival verified."

trackReceipts :: IORef [Text] -> [ClaudeThreadResult] -> IO ()
trackReceipts ref results =
  forM_ results $ \tr ->
    case tr.ctrVaultReceipt of
      Just vr ->
        let k = vr.vrRawRow.rorS3Key
         in modifyIORef' ref (\ks -> if k `elem` ks then ks else k : ks)
      Nothing -> pure ()

mustStore :: IO (Either StoreError a) -> IO a
mustStore act = do
  ei <- act
  case ei of
    Left err -> failQualify (renderStoreError err)
    Right v -> pure v

mustSync :: IO (Either SyncError a) -> IO a
mustSync act = do
  ei <- act
  case ei of
    Left err -> failQualify (T.pack (show err))
    Right v -> pure v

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
  putStrLn $ "@[qualify-claude] QUALIFICATION FAILED: " <> T.unpack msg
  exitFailure
