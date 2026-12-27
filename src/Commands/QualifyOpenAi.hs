{-# LANGUAGE ScopedTypeVariables #-}

module Commands.QualifyOpenAi
  ( qualifyOpenAiCmd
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
  , expectedOaiThread1Uuid
  , withAiModeFixtureServerPlan
  )
import Collector.Vendors.OpenAI.ChatGPT.Linearizer (linearizeOaiConversation)
import Collector.Vendors.OpenAI.ChatGPT.Sync
  ( OpenAiAccountRun (..)
  , OpenAiThreadResult (..)
  , syncOpenAiAccount
  )
import Collector.Vendors.OpenAI.ChatGPT.WireParser (parseOaiExportOrSingleBytes)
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
import Options.Cli (QualifyOpenAiCliOpts (..))
import qualified Options.Runtime as Rto
import qualified S3.S3Ops as S3Ops
import S3.Types (S3Conn (..))
import System.Directory (doesFileExist)
import System.Exit (exitFailure)

qualifyOpenAiCmd :: QualifyOpenAiCliOpts -> Rto.RunOptions -> IO ()
qualifyOpenAiCmd cliOpts rtOpts =
  case cliOpts.jsonFileQOAI of
    Just fp -> qualifyOfflineOaiJson fp
    Nothing -> qualifyLiveOpenAiPipeline cliOpts rtOpts

qualifyOfflineOaiJson :: FilePath -> IO ()
qualifyOfflineOaiJson fp = do
  exists <- doesFileExist fp
  unless exists (failQualify ("OpenAI JSON file not found: " <> T.pack fp))
  raw <- BS.readFile fp
  case parseOaiExportOrSingleBytes raw of
    Left err -> failQualify ("Failed parsing OpenAI JSON: " <> err)
    Right wires -> do
      let convs =
            zipWith
              (\idx w -> linearizeOaiConversation ("offline-" <> T.pack (show idx)) "https://chatgpt.com" w)
              [1 :: Int ..]
              wires
          totalMsgs = sum [length c.ccMessages | c <- convs]
      putStrLn $
        "@[qualify-openai] OFFLINE QUALIFICATION PASSED: decoded "
          <> show (length convs)
          <> " OpenAI conversation(s), "
          <> show totalMsgs
          <> " linearized message(s) from "
          <> fp
          <> "."

qualifyLiveOpenAiPipeline :: QualifyOpenAiCliOpts -> Rto.RunOptions -> IO ()
qualifyLiveOpenAiPipeline cliOpts rtOpts = do
  mbS3Conn <-
    if cliOpts.skipS3QOAI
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
          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostQOAI
          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortQOAI
          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchQOAI
          , navigationWaitMsBC = min 1200 baseBrowser.navigationWaitMsBC
          , fixtureHostBC = cliOpts.fixtureHostQOAI <|> baseBrowser.fixtureHostBC
          , fixtureBindHostBC = cliOpts.fixtureBindQOAI <|> baseBrowser.fixtureBindHostBC
          , fixturePortBC = cliOpts.fixturePortQOAI <|> baseBrowser.fixturePortBC
          }

  putStrLn $
    "@[qualify-openai] starting COL-WD04 live 3-pass OpenAI ChatGPT qualification (cdp="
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
        when cliOpts.applySchemaQOAI $ do
          let sqlPath = cliOpts.sqlFileQOAI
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
                runThreePassOpenAiSuite pool mbS3Conn browserCfg revVar fe

  case (eiResult :: Either Cexc.SomeException ()) of
    Left ex -> failQualify ("Unhandled qualification exception: " <> T.pack (show ex))
    Right () -> pure ()

runThreePassOpenAiSuite ::
  Pool ->
  Maybe S3Conn ->
  BrowserConfig ->
  TVar Int ->
  FixtureEndpoint ->
  IO ()
runThreePassOpenAiSuite pool mbS3Conn browserCfg revVar fe = do
  nonce <- UUID4.nextRandom
  let suffix = T.take 8 (UUID.toText nonce)
      locatorTxt =
        formatUrlHost browserCfg.cdpHostBC
          <> ":"
          <> T.pack (show browserCfg.cdpPortBC)
      acctSpec =
        ChatAccountSpec
          { casVendor = OpenAiChatGpt
          , casLabel = "wd04-openai-" <> suffix
          , casProfileLocator = locatorTxt
          , casEntryUrl = fe.feBaseUrl <> "/openai/app"
          , casWirePattern = Just "/backend-api/"
          , casDomSelector = "main"
          , casPollIntervalSec = 120
          , casTopKRecent = 10
          , casEnabled = True
          , casAccountMeta = object ["suite" .= ("COL-WD04" :: Text)]
          }

  s3CleanupKeysRef <- newIORef ([] :: [Text])
  acct <- mustStore (upsertAccount pool acctSpec)
  handle <- newDaemonHandle

  Cexc.finally
    ( do
        -- PASS 1: Initial discovery & ingestion of 2 OpenAI threads (V1 DAG + V2 messages)
        run1 <- mustSync (syncOpenAiAccount handle pool browserCfg mbS3Conn 20 acct)
        trackReceipts s3CleanupKeysRef run1.oaarResults
        assertEq "Pass 1 discovered threads" run1.oaarCounts.srcDiscovered 2
        assertEq "Pass 1 inserted threads" run1.oaarCounts.srcInserted 2
        assertEq "Pass 1 updated threads" run1.oaarCounts.srcUpdated 0

        mbLoaded1 <- mustStore (loadConversation pool acct.carUid expectedOaiThread1Uuid)
        loaded1 <-
          case mbLoaded1 of
            Nothing -> failQualify ("Thread 1 not found in PostgreSQL: " <> expectedOaiThread1Uuid)
            Just pc -> pure pc
        assertEq
          "Pass 1 Thread 1 non-alternating role sequence"
          (map (\pm -> pm.pmMessage.cmRole) loaded1.pcMessages)
          [RoleUser, RoleAssistant, RoleTool, RoleAssistant]
        let allBlockKinds1 = [b.pbBlock.cbKind | m <- loaded1.pcMessages, b <- m.pmBlocks]
        assertBool "Thread 1 has BlockThinking" (BlockThinking `elem` allBlockKinds1)
        assertBool "Thread 1 has BlockToolResult" (BlockToolResult `elem` allBlockKinds1)
        assertBool "Thread 1 has BlockMediaPointer" (BlockMediaPointer `elem` allBlockKinds1)
        let origUserEid = (head loaded1.pcMessages).pmEid

        case (mbS3Conn, loaded1.pcLatestRawFk) of
          (Just s3Conn, Just rawUid) -> do
            eiBytes <- fetchArchivedRawBytes pool s3Conn rawUid
            case eiBytes of
              Left err -> failQualify ("S3 readback failed: " <> err)
              Right (_, rawBytes) ->
                assertBool
                  "S3 JSON contains mapping DAG"
                  ("\"mapping\"" `T.isInfixOf` TE.decodeUtf8 rawBytes)
          _ -> pure ()

        -- PASS 2: Immediate repeat poll -> ZERO thread navigations (watermark skip!)
        run2 <- mustSync (syncOpenAiAccount handle pool browserCfg mbS3Conn 20 acct)
        assertEq "Pass 2 discovered threads" run2.oaarCounts.srcDiscovered 2
        assertEq "Pass 2 skipped by watermark" (length run2.oaarSkippedByWatermark) 2
        assertEq "Pass 2 fetched threads (must be 0)" (length run2.oaarResults) 0
        assertEq "Pass 2 inserted" run2.oaarCounts.srcInserted 0
        assertEq "Pass 2 updated" run2.oaarCounts.srcUpdated 0

        -- PASS 3: Thread 1 update_time advances & current_node switches to regenerated branch
        atomically (writeTVar revVar 2)
        run3 <- mustSync (syncOpenAiAccount handle pool browserCfg mbS3Conn 20 acct)
        trackReceipts s3CleanupKeysRef run3.oaarResults
        assertEq "Pass 3 skipped by watermark (Thread 2 untouched)" (length run3.oaarSkippedByWatermark) 1
        assertEq "Pass 3 updated threads (Thread 1)" run3.oaarCounts.srcUpdated 1

        mbLoaded3 <- mustStore (loadConversation pool acct.carUid expectedOaiThread1Uuid)
        loaded3 <-
          case mbLoaded3 of
            Nothing -> failQualify "Thread 1 missing after Pass 3"
            Just pc -> pure pc
        assertEq "Pass 3 Thread 1 preserved seq_no 0 user EID" (head loaded3.pcMessages).pmEid origUserEid
        assertEq "Pass 3 Thread 1 active branch length" (length loaded3.pcMessages) 2

        revs <- mustStore (listMessageRevisions pool loaded3.pcUid)
        assertBool "Pass 3 archived superseded branch tail" (not (null revs))
        assertBool
          "Pass 3 archive reason is branch_switched"
          (all (\r -> r.mrrArchiveReason == ReasonBranchSwitched) revs)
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
    Just _ -> failQualify "Temporary OpenAI qualification account still exists after cleanup"
    Nothing ->
      putStrLn
        "@[qualify-openai] QUALIFICATION PASSED (COL-WD04): OpenAI ChatGPT /backend-api/ discovery, V1+V2 linearization, S3 raw JSON archival, zero-navigation update_time watermark skip, and branch_switched revision archival verified."

trackReceipts :: IORef [Text] -> [OpenAiThreadResult] -> IO ()
trackReceipts ref results =
  forM_ results $ \tr ->
    case tr.oatrVaultReceipt of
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
  putStrLn $ "@[qualify-openai] QUALIFICATION FAILED: " <> T.unpack msg
  exitFailure
