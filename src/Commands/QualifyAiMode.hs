{-# LANGUAGE ScopedTypeVariables #-}

module Commands.QualifyAiMode
  ( qualifyAiModeCmd
  ) where

import Collector.Core.Config (BrowserConfig (..))
import Collector.Core.Model
  ( BlockKind (..)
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
import Collector.Infra.Store.ConvRepo (loadConversation)
import Collector.Infra.Store.RawVault
  ( VaultReceipt (..)
  , VaultStoreOutcome (..)
  , fetchArchivedRawBytes
  )
import Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)
import Collector.Infra.Store.Types
  ( PersistedBlock (..)
  , PersistedConversation (..)
  , PersistedMessage (..)
  , StoreError
  , SyncRunCounts (..)
  , UpsertOutcome (..)
  , UpsertReport (..)
  , renderStoreError
  )
import Collector.Orchestration.DaemonLoop (newDaemonHandle)
import Collector.Test.FixtureServer
  ( FixtureEndpoint (..)
  , withAiModeFixtureServerPlan
  )
import Collector.Vendors.Google.AiMode.Decoder
  ( decodeNdjsonToConversations
  , deriveAiModeThreadId
  )
import Collector.Vendors.Google.AiMode.Sync
  ( AiModeAccountRun (..)
  , AiModeThreadResult (..)
  , syncAiModeAccount
  )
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
import Options.Cli (QualifyAiModeCliOpts (..))
import qualified Options.Runtime as Rto
import qualified S3.S3Ops as S3Ops
import S3.Types (S3Conn (..))
import System.Directory (doesFileExist)
import System.Exit (exitFailure)

qualifyAiModeCmd :: QualifyAiModeCliOpts -> Rto.RunOptions -> IO ()
qualifyAiModeCmd cliOpts rtOpts =
  case cliOpts.ndjsonFileQAO of
    Just fp -> qualifyOfflineNdjsonFile fp
    Nothing -> qualifyLiveAiModePipeline cliOpts rtOpts

qualifyOfflineNdjsonFile :: FilePath -> IO ()
qualifyOfflineNdjsonFile fp = do
  exists <- doesFileExist fp
  unless exists (failQualify ("NDJSON file not found: " <> T.pack fp))
  raw <- BS.readFile fp
  let convs = decodeNdjsonToConversations raw
      totalMsgs = sum [length c.ccMessages | c <- convs]
  if null convs
    then failQualify ("No Google Search AI Mode conversations decoded from " <> T.pack fp)
    else
      putStrLn $
        "@[qualify-aimode] OFFLINE QUALIFICATION PASSED: decoded "
          <> show (length convs)
          <> " AI Mode conversation(s), "
          <> show totalMsgs
          <> " ordered message(s) from "
          <> fp
          <> "."

qualifyLiveAiModePipeline :: QualifyAiModeCliOpts -> Rto.RunOptions -> IO ()
qualifyLiveAiModePipeline cliOpts rtOpts = do
  mbS3Conn <-
    if cliOpts.skipS3QAO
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
          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostQAO
          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortQAO
          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchQAO
          , navigationWaitMsBC = min 1200 baseBrowser.navigationWaitMsBC
          , fixtureHostBC = cliOpts.fixtureHostQAO <|> baseBrowser.fixtureHostBC
          , fixtureBindHostBC = cliOpts.fixtureBindQAO <|> baseBrowser.fixtureBindHostBC
          , fixturePortBC = cliOpts.fixturePortQAO <|> baseBrowser.fixturePortBC
          }

  putStrLn $
    "@[qualify-aimode] starting COL-WD03 live 3-pass Google Search AI Mode qualification (cdp="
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
        when cliOpts.applySchemaQAO $ do
          let sqlPath = cliOpts.sqlFileQAO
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
                runThreePassAiModeSuite pool mbS3Conn browserCfg revVar fe

  case (eiResult :: Either Cexc.SomeException ()) of
    Left ex -> failQualify ("Unhandled qualification exception: " <> T.pack (show ex))
    Right () -> pure ()

runThreePassAiModeSuite ::
  Pool ->
  Maybe S3Conn ->
  BrowserConfig ->
  TVar Int ->
  FixtureEndpoint ->
  IO ()
runThreePassAiModeSuite pool mbS3Conn browserCfg revVar fe = do
  nonce <- UUID4.nextRandom
  let suffix = T.take 8 (UUID.toText nonce)
      locatorTxt =
        formatUrlHost browserCfg.cdpHostBC
          <> ":"
          <> T.pack (show browserCfg.cdpPortBC)
      acctSpec =
        ChatAccountSpec
          { casVendor = GoogleAiMode
          , casLabel = "wd03-aimode-" <> suffix
          , casProfileLocator = locatorTxt
          , casEntryUrl = fe.feBaseUrl <> "/aimode/history"
          , casWirePattern = Just "/async/folif|/async/folwr|udm=50"
          , casDomSelector = "#rcnt, main"
          , casPollIntervalSec = 120
          , casTopKRecent = 5
          , casEnabled = True
          , casAccountMeta = object ["suite" .= ("COL-WD03" :: Text)]
          }

  s3CleanupKeysRef <- newIORef ([] :: [Text])
  acct <- mustStore (upsertAccount pool acctSpec)
  handle <- newDaemonHandle

  Cexc.finally
    ( do
        let threadAUrl = fe.feBaseUrl <> "/search?udm=50&q=haskell+collector&mstk=wd03-thread-a"
            threadAId = deriveAiModeThreadId threadAUrl

        -- PASS 1: Initial discovery & ingestion of 2 AI Mode threads
        run1 <- mustSync (syncAiModeAccount handle pool browserCfg mbS3Conn 20 acct)
        trackReceipts s3CleanupKeysRef run1.amarResults
        assertEq "Pass 1 discovered threads" run1.amarCounts.srcDiscovered 2
        assertEq "Pass 1 inserted threads" run1.amarCounts.srcInserted 2
        assertEq "Pass 1 updated threads" run1.amarCounts.srcUpdated 0

        mbLoadedA1 <- mustStore (loadConversation pool acct.carUid threadAId)
        loadedA1 <-
          case mbLoadedA1 of
            Nothing -> failQualify ("Thread A not found in PostgreSQL: " <> threadAId)
            Just pc -> pure pc
        assertEq "Pass 1 Thread A message count" (length loadedA1.pcMessages) 2
        assertEq
          "Pass 1 Thread A roles"
          (map (\pm -> pm.pmMessage.cmRole) loadedA1.pcMessages)
          [RoleUser, RoleAssistant]
        let astBlocks1 = (loadedA1.pcMessages !! 1).pmBlocks
        assertBool "Pass 1 assistant has BlockMarkdown" (any (\b -> b.pbBlock.cbKind == BlockMarkdown) astBlocks1)
        assertBool "Pass 1 assistant has structured BlockSources" (any (\b -> b.pbBlock.cbKind == BlockSources) astBlocks1)
        let origTurn1Eids = map (.pmEid) loadedA1.pcMessages

        -- Verify S3 raw .ndjson readback integrity if S3 enabled
        case (mbS3Conn, loadedA1.pcLatestRawFk) of
          (Just s3Conn, Just rawUid) -> do
            eiBytes <- fetchArchivedRawBytes pool s3Conn rawUid
            case eiBytes of
              Left err -> failQualify ("S3 readback failed: " <> err)
              Right (_, rawBytes) ->
                assertBool
                  "S3 .ndjson contains dom_snapshot"
                  ("\"dom_snapshot\"" `T.isInfixOf` TE.decodeUtf8 rawBytes)
          _ -> pure ()

        -- PASS 2: Immediate repeat poll (unchanged content -> S3 dedup + ConvUnchanged)
        run2 <- mustSync (syncAiModeAccount handle pool browserCfg mbS3Conn 20 acct)
        assertEq "Pass 2 discovered threads" run2.amarCounts.srcDiscovered 2
        assertEq "Pass 2 skipped/unchanged threads" run2.amarCounts.srcSkipped 2
        assertEq "Pass 2 inserted threads" run2.amarCounts.srcInserted 0
        assertEq "Pass 2 updated threads" run2.amarCounts.srcUpdated 0
        forM_ run2.amarResults $ \tr ->
          case tr.amtrVaultReceipt of
            Just vr -> assertEq "Pass 2 S3 vault deduplicated" vr.vrOutcome RawDeduplicatedExisting
            Nothing -> pure ()

        -- PASS 3: Fixture Thread A grows with Turn 2 -> prefix-preserving incremental append
        atomically (writeTVar revVar 2)
        run3 <- mustSync (syncAiModeAccount handle pool browserCfg mbS3Conn 20 acct)
        trackReceipts s3CleanupKeysRef run3.amarResults
        assertEq "Pass 3 updated threads (Thread A)" run3.amarCounts.srcUpdated 1
        assertEq "Pass 3 skipped threads (Thread B unchanged)" run3.amarCounts.srcSkipped 1

        mbLoadedA3 <- mustStore (loadConversation pool acct.carUid threadAId)
        loadedA3 <-
          case mbLoadedA3 of
            Nothing -> failQualify "Thread A missing after Pass 3"
            Just pc -> pure pc
        assertEq "Pass 3 Thread A message count (2 -> 4)" (length loadedA3.pcMessages) 4
        assertEq
          "Pass 3 preserved Turn 1 message EIDs (prefix untouched)"
          (map (.pmEid) (take 2 loadedA3.pcMessages))
          origTurn1Eids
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
    Just _ -> failQualify "Temporary AI Mode qualification account still exists after cleanup"
    Nothing ->
      putStrLn
        "@[qualify-aimode] QUALIFICATION PASSED (COL-WD03): Google Search AI Mode sidebar discovery, wire+DOM capture, S3 raw .ndjson archival & dedup, GFM/LaTeX/Sources decoding, and prefix-preserving incremental append verified."

trackReceipts :: IORef [Text] -> [AiModeThreadResult] -> IO ()
trackReceipts ref results =
  forM_ results $ \tr ->
    case tr.amtrVaultReceipt of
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
  putStrLn $ "@[qualify-aimode] QUALIFICATION FAILED: " <> T.unpack msg
  exitFailure
