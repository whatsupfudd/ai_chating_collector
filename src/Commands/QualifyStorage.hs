{-# LANGUAGE ScopedTypeVariables #-}

module Commands.QualifyStorage
  ( qualifyStorageCmd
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
  , RawCaptureKind (..)
  , RawObjectRow (..)
  , mkMarkdownBlock
  )
import Collector.Core.Types (VendorId (..), renderCdpError)
import Collector.Infra.Browser.Endpoint
  ( formatUrlHost
  , planFixtureEndpoint
  )
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Infra.Browser.TabSession (ensureAnchorTab)
import Collector.Infra.Store.AccountRepo
  ( deleteAccount
  , getAccountByUid
  , upsertAccount
  )
import Collector.Infra.Store.ConvRepo
  ( loadConversation
  , loadConversationByUid
  , upsertConversation
  )
import Collector.Infra.Store.RawVault
  ( VaultReceipt (..)
  , VaultStoreOutcome (..)
  , archiveRawCapture
  , fetchArchivedRawBytes
  )
import Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)
import Collector.Infra.Store.Types
  ( PersistedConversation (..)
  , PersistedMessage (..)
  , StoreError
  , UpsertOutcome (..)
  , UpsertReport (..)
  , renderStoreError
  )
import Collector.Orchestration.AccountSync
  ( AccountSyncSummary (..)
  , syncRegisteredAccount
  )
import Collector.Test.FixtureServer
  ( FixtureEndpoint (..)
  , expectedFixtureConversationId
  , withFixtureServerPlan
  )
import Collector.Vendors.Probe.Driver (driverForVendor)
import Control.Applicative ((<|>))
import qualified Control.Exception as Cexc
import Control.Monad (forM_, unless, when)
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import qualified DB.Opers as Dbo
import Data.Aeson (object, (.=))
import qualified Data.ByteString as Bs
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID4
import Hasql.Pool (Pool, use)
import Options.Cli (QualifyStorageCliOpts (..))
import qualified Options.Runtime as Rto
import qualified S3.S3Ops as S3Ops
import S3.Types (S3Config (..), S3Conn (..))
import System.Directory (doesFileExist)
import System.Exit (exitFailure)

qualifyStorageCmd :: QualifyStorageCliOpts -> Rto.RunOptions -> IO ()
qualifyStorageCmd cliOpts rtOpts = do
  s3Cfg <-
    case rtOpts.s3store of
      Nothing ->
        failQualify
          "Missing 's3store' configuration in config.yaml. Configure s3store (accessKey, secretKey, host, region, bucket) before running qualify-storage."
      Just cfg -> pure cfg

  let s3Conn = S3Ops.makeS3Conn s3Cfg
      baseBrowser = rtOpts.browserConf
      browserCfg =
        baseBrowser
          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostQSTO
          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortQSTO
          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchQSTO
          , navigationWaitMsBC = min 1200 baseBrowser.navigationWaitMsBC
          , fixtureHostBC = cliOpts.fixtureHostQSTO <|> baseBrowser.fixtureHostBC
          , fixtureBindHostBC = cliOpts.fixtureBindQSTO <|> baseBrowser.fixtureBindHostBC
          , fixturePortBC = cliOpts.fixturePortQSTO <|> baseBrowser.fixturePortBC
          }

  putStrLn $
    "@[qualify-storage] starting COL-WD02-D S3 (minio-hs) + PostgreSQL dual-store qualification (s3="
      <> T.unpack s3Cfg.host
      <> "/"
      <> T.unpack s3Cfg.bucket
      <> ", skipCdp="
      <> show cliOpts.skipCdpQSTO
      <> ")..."

  eiBucket <- S3Ops.ensureBucket s3Conn
  case eiBucket of
    Left err -> failQualify ("S3 bucket readiness failed: " <> T.pack err)
    Right () -> putStrLn $ "@[qualify-storage] S3 bucket '" <> T.unpack s3Conn.bucketCn <> "' ready."

  eiResult <-
    Cexc.try $
      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool -> do
        when cliOpts.applySchemaQSTO $ do
          let sqlPath = cliOpts.sqlFileQSTO
          exists <- doesFileExist sqlPath
          unless exists (failQualify ("SQL DDL file not found: " <> T.pack sqlPath))
          ddlBytes <- Bs.readFile sqlPath
          eiDdl <- use pool (Dbo.applyRawDdl ddlBytes)
          case eiDdl of
            Left err -> failQualify ("Failed applying DDL: " <> T.pack (show err))
            Right () -> putStrLn $ "@[qualify-storage] applied schema script " <> sqlPath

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

        runDualStoreSuite pool s3Conn browserCfg cliOpts.skipCdpQSTO

  case (eiResult :: Either Cexc.SomeException ()) of
    Left ex -> failQualify ("Unhandled qualification exception: " <> T.pack (show ex))
    Right () -> pure ()

runDualStoreSuite :: Pool -> S3Conn -> BrowserConfig -> Bool -> IO ()
runDualStoreSuite pool s3Conn browserCfg skipCdp = do
  nonce <- UUID4.nextRandom
  let suffix = T.take 8 (UUID.toText nonce)
      testLabel = "wd02d-qualify-" <> suffix
      locatorTxt =
        formatUrlHost browserCfg.cdpHostBC
          <> ":"
          <> T.pack (show browserCfg.cdpPortBC)
      acctSpec =
        ChatAccountSpec
          { casVendor = ProbeVendor
          , casLabel = testLabel
          , casProfileLocator = locatorTxt
          , casEntryUrl = "http://127.0.0.1:18885/chat"
          , casWirePattern = Just "/api/"
          , casDomSelector = "#chat-root"
          , casPollIntervalSec = 120
          , casTopKRecent = 10
          , casEnabled = True
          , casAccountMeta = object ["suite" .= ("COL-WD02-D" :: Text)]
          }

  s3CleanupKeysRef <- newIORef ([] :: [Text])
  acct <- mustStore (upsertAccount pool acctSpec)

  Cexc.finally
    ( do
        exerciseS3VaultAndPg pool s3Conn s3CleanupKeysRef acct suffix
        unless skipCdp $
          exerciseEndToEndCdpS3Pg pool s3Conn s3CleanupKeysRef browserCfg acct
    )
    ( do
        keysToClean <- readIORef s3CleanupKeysRef
        forM_ keysToClean $ \k -> do
          _ <- S3Ops.deleteFile s3Conn k
          pure ()
        _ <- deleteAccount pool acct.carUid
        pure ()
    )

  mbAfter <- mustStore (getAccountByUid pool acct.carUid)
  case mbAfter of
    Just _ -> failQualify "Temporary account still exists after cleanup"
    Nothing ->
      putStrLn $
        "@[qualify-storage] QUALIFICATION PASSED (COL-WD02-D): minio-hs S3 upload, SHA-256 pre-upload dedup, byte-for-byte S3 readback integrity, raw_object FK linkage"
          <> (if skipCdp then "" else ", and live 2-pass CDP -> S3 -> PostgreSQL idempotency")
          <> " verified."

exerciseS3VaultAndPg ::
  Pool ->
  S3Conn ->
  IORef [Text] ->
  ChatAccountRow ->
  Text ->
  IO ()
exerciseS3VaultAndPg pool s3Conn cleanupRef acct suffix = do
  now <- getCurrentTime
  let threadId = "thread-wd02d-" <> suffix
      rawPayload =
        TE.encodeUtf8 $
          T.unlines
            [ "{\"kind\":\"wire\",\"seq\":0,\"url\":\"https://vendor.example/api/1\",\"body\":\"{\\\"turn\\\":1}\"}"
            , "{\"kind\":\"dom_snapshot\",\"url\":\"https://vendor.example/chat\",\"body\":\"<main>Hello S3 Vault</main>\"}"
            ]

  -- 1. First archive uploads object to S3 and inserts chat.raw_object
  receipt1 <-
    mustEither $
      archiveRawCapture
        pool
        s3Conn
        acct
        (Just threadId)
        CaptureNdjsonBundle
        (Just "application/x-ndjson")
        now
        rawPayload
  trackS3Key cleanupRef receipt1.vrRawRow.rorS3Key
  assertEq "first archive outcome" receipt1.vrOutcome RawUploadedNew
  assertEq "ledgered bucket" receipt1.vrRawRow.rorS3Bucket s3Conn.bucketCn
  assertEq "ledgered byte_size" receipt1.vrRawRow.rorByteSize (fromIntegral (Bs.length rawPayload))

  -- 2. Second archive of identical bytes hits SHA-256 dedup without re-uploading
  receipt2 <-
    mustEither $
      archiveRawCapture
        pool
        s3Conn
        acct
        (Just threadId)
        CaptureNdjsonBundle
        (Just "application/x-ndjson")
        now
        rawPayload
  assertEq "second archive outcome (dedup)" receipt2.vrOutcome RawDeduplicatedExisting
  assertEq "dedup raw_object uid" receipt2.vrRawRow.rorUid receipt1.vrRawRow.rorUid
  assertEq "dedup s3_key" receipt2.vrRawRow.rorS3Key receipt1.vrRawRow.rorS3Key

  -- 3. Read back from S3 via fetchArchivedRawBytes and verify byte-for-byte + SHA-256 match
  (fetchedRow, fetchedBytes) <-
    mustEither (fetchArchivedRawBytes pool s3Conn receipt1.vrRawRow.rorUid)
  assertEq "fetched raw_object uid" fetchedRow.rorUid receipt1.vrRawRow.rorUid
  assertEq "S3 round-trip bytes" fetchedBytes rawPayload

  -- 4. Link non-alternating conversation + messages to chat.raw_object FK
  let mkMsg role vid blocks =
        CanonicalMessage
          { cmVendorMsgId = Just vid
          , cmVendorParentId = Nothing
          , cmRole = role
          , cmAuthorName = Nothing
          , cmRemoteCreatedAt = Just now
          , cmRemoteUpdatedAt = Just now
          , cmIsComplete = True
          , cmBlocks = blocks
          , cmVendorMeta = object []
          }
      conv =
        CanonicalConversation
          { ccVendor = ProbeVendor
          , ccVendorThreadId = threadId
          , ccSourceUrl = "https://vendor.example/chat/" <> threadId
          , ccTitle = "WD02-D S3 Linked Conversation"
          , ccRemoteCreatedAt = Just now
          , ccRemoteUpdatedAt = Just now
          , ccActiveLeafVendorId = Just "m2"
          , ccMessages =
              [ mkMsg RoleUser "m0" [mkMarkdownBlock "User prompt 1"]
              , mkMsg RoleUser "m1" [mkMarkdownBlock "User prompt 2 without intermediate reply"]
              , mkMsg
                  RoleAssistant
                  "m2"
                  [ CanonicalBlock BlockThinking Nothing (Just "Plan") "Checking S3 vault..." (object [])
                  , mkMarkdownBlock "Dual-store answer linked to raw S3 capture."
                  ]
              ]
          , ccConversationMeta = object ["s3_key" .= receipt1.vrRawRow.rorS3Key]
          }

  upRep <- mustStore (upsertConversation pool acct.carUid (Just receipt1.vrRawRow.rorUid) conv)
  assertEq "dual-store conversation insert" upRep.urOutcome ConvInserted

  mbLoaded <- mustStore (loadConversation pool acct.carUid threadId)
  case mbLoaded of
    Nothing -> failQualify "Failed loading S3-linked conversation from PostgreSQL"
    Just loaded -> do
      assertEq "conversation latest_raw_fk" loaded.pcLatestRawFk (Just receipt1.vrRawRow.rorUid)
      assertEq
        "all message raw_object_fk pointers"
        (map (.pmRawObjectFk) loaded.pcMessages)
        [Just receipt1.vrRawRow.rorUid, Just receipt1.vrRawRow.rorUid, Just receipt1.vrRawRow.rorUid]

exerciseEndToEndCdpS3Pg ::
  Pool ->
  S3Conn ->
  IORef [Text] ->
  BrowserConfig ->
  ChatAccountRow ->
  IO ()
exerciseEndToEndCdpS3Pg pool s3Conn cleanupRef browserCfg baseAcct = do
  eiPlan <- planFixtureEndpoint browserCfg
  plan <-
    case eiPlan of
      Left err -> failQualify err
      Right p -> pure p

  withFixtureServerPlan plan $ \fe ->
    withManagedBrowser browserCfg $ do
      eiAnchor <- ensureAnchorTab browserCfg
      case eiAnchor of
        Left err -> failQualify ("CDP anchor tab check failed: " <> renderCdpError err)
        Right () -> do
          let liveAcct =
                baseAcct
                  { carEntryUrl = fe.feBaseUrl <> "/chat"
                  , carWirePattern = Just "/api/"
                  , carDomSelector = "#chat-root"
                  }

          -- Pass 1: Live Chromium CDP -> S3 upload -> PostgreSQL insert
          sum1 <- syncRegisteredAccount pool browserCfg (Just s3Conn) driverForVendor liveAcct
          (rep1, vr1) <-
            case sum1 of
              AccountSyncOk _ r (Just vr) -> pure (r, vr)
              other ->
                failQualify ("Expected Pass 1 AccountSyncOk with S3 VaultReceipt, got: " <> T.pack (show other))
          trackS3Key cleanupRef vr1.vrRawRow.rorS3Key
          assertEq "Pass 1 conversation outcome" rep1.urOutcome ConvInserted
          assertEq "Pass 1 S3 vault outcome" vr1.vrOutcome RawUploadedNew

          (_, ndjsonBytes) <-
            mustEither (fetchArchivedRawBytes pool s3Conn vr1.vrRawRow.rorUid)
          let ndjsonTxt = TE.decodeUtf8 ndjsonBytes
          assertBool
            "S3 NDJSON contains /api/conversations wire frame"
            ("/api/conversations" `T.isInfixOf` ndjsonTxt)
          assertBool
            "S3 NDJSON contains conversation payload wire frame"
            (expectedFixtureConversationId `T.isInfixOf` ndjsonTxt)
          assertBool
            "S3 NDJSON contains hydrated dom_snapshot"
            ("\"dom_snapshot\"" `T.isInfixOf` ndjsonTxt)

          mbConv1 <- mustStore (loadConversationByUid pool rep1.urConversationUid)
          case mbConv1 of
            Nothing -> failQualify "Failed loading live CDP conversation by uid"
            Just c1 ->
              assertEq "live CDP conversation latest_raw_fk" c1.pcLatestRawFk (Just vr1.vrRawRow.rorUid)

          -- Pass 2: Immediate repeat pass -> S3 SHA-256 dedup + PostgreSQL ConvUnchanged
          sum2 <- syncRegisteredAccount pool browserCfg (Just s3Conn) driverForVendor liveAcct
          case sum2 of
            AccountSyncOk _ rep2 (Just vr2) -> do
              assertEq "Pass 2 conversation outcome" rep2.urOutcome ConvUnchanged
              assertEq "Pass 2 S3 vault outcome" vr2.vrOutcome RawDeduplicatedExisting
              assertEq "Pass 2 deduplicated raw_object uid" vr2.vrRawRow.rorUid vr1.vrRawRow.rorUid
            other ->
              failQualify ("Expected Pass 2 deduplicated AccountSyncOk, got: " <> T.pack (show other))

trackS3Key :: IORef [Text] -> Text -> IO ()
trackS3Key ref k =
  modifyIORef' ref (\ks -> if k `elem` ks then ks else k : ks)

mustStore :: IO (Either StoreError a) -> IO a
mustStore act = do
  ei <- act
  case ei of
    Left err -> failQualify (renderStoreError err)
    Right v -> pure v

mustEither :: IO (Either Text a) -> IO a
mustEither act = do
  ei <- act
  case ei of
    Left err -> failQualify err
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
  putStrLn $ "@[qualify-storage] QUALIFICATION FAILED: " <> T.unpack msg
  exitFailure