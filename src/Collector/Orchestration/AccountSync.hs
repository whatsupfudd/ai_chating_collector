{-# LANGUAGE DerivingStrategies #-}

module Collector.Orchestration.AccountSync
  ( AccountSyncSummary (..)
  , verifySchemaReady
  , syncRegisteredAccount
  , syncAccountsBatch
  , runDbDaemonLoop
  , runDbDaemonLoopManaged
  , renderAccountSyncSummary
  ) where

import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), OpsConfig (..), defaultOpsConf)
import Collector.Core.Model
  ( AccountAuthState (..)
  , BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , ChatAccountRow (..)
  , MessageRole (..)
  , RawCaptureKind (..)
  , RawObjectRow (..)
  , SyncRunOutcome (..)
  )
import Collector.Core.Provider (VendorDriver (..))
import Collector.Core.Types
  ( InterrogationBundle (..)
  , InterrogationReport (..)
  , SyncError (..)
  , VendorId (..)
  , renderSyncError
  , vendorSlug
  )
import Collector.Infra.Store.AccountRepo
  ( finishSyncRun
  , listAccounts
  , listDueAccounts
  , recordAccountPollFailure
  , recordAccountPollOk
  , resolveAccountSelector
  , startSyncRun
  )
import Collector.Infra.Store.ConvRepo (upsertConversation)
import Collector.Infra.Store.DeltaPlan (accountToTarget)
import Collector.Infra.Store.RawVault
  ( VaultReceipt (..)
  , archiveRawCapture
  , serializeBundleNdjson
  )
import Collector.Infra.Ops.Alerts (AlertState, notifyAuthAlert)
import Collector.Infra.Ops.Retry (RetryPolicy (..), defaultRetryPolicy, retryWithBackoff)
import Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)
import Control.Concurrent.STM (atomically, modifyTVar')
import S3.Types (S3Conn (..))
import Collector.Infra.Store.Types
  ( SyncRunCounts (..)
  , UpsertOutcome (..)
  , UpsertReport (..)
  , renderStoreError
  , zeroSyncRunCounts
  )
import Collector.Orchestration.DaemonLoop
  ( DaemonHandle (..)
  , computeCycleDelayMs
  , isShutdownRequested
  , newDaemonHandle
  , sleepInterruptibleMs
  )
import Collector.Vendors.Google.AiMode.Sync
  ( AiModeAccountRun (..)
  , syncAiModeAccount
  )
import Collector.Vendors.Anthropic.Claude.Sync
  ( ClaudeAccountRun (..)
  , syncClaudeAccount
  )
import Collector.Vendors.OpenAI.ChatGPT.Sync
  ( OpenAiAccountRun (..)
  , syncOpenAiAccount
  )
import qualified DB.Opers as Dbo
import Data.Aeson (object, (.=))
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import Hasql.Pool (Pool, use)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data AccountSyncSummary
  = AccountSyncOk ChatAccountRow UpsertReport (Maybe VaultReceipt)
  | AccountSyncBatchOk ChatAccountRow SyncRunCounts
  | AccountSyncFailed ChatAccountRow Text
  deriving stock (Eq, Show)

verifySchemaReady :: Pool -> IO (Either Text ())
verifySchemaReady pool = do
  eiSnap <- use pool Dbo.inspectChatCatalog
  pure $ case eiSnap of
    Left uErr -> Left ("PostgreSQL connection/catalog error: " <> T.pack (show uErr))
    Right snap ->
      case verifyCatalogSnapshot snap of
        [] -> Right ()
        (firstIssue : rest) ->
          Left
            ( "PostgreSQL chat.* schema is not ready ("
                <> T.pack (show (1 + length rest))
                <> " issue(s)); run 'collector qualify-schema --apply'. First issue: "
                <> firstIssue
            )

-- | Execute one interrogation + DB persistence pass for a single registered
-- account row, recording @chat.sync_run@ and @chat.account@ poll telemetry.
syncRegisteredAccount ::
  Pool ->
  BrowserConfig ->
  Maybe S3Conn ->
  (VendorId -> VendorDriver) ->
  ChatAccountRow ->
  IO AccountSyncSummary
syncRegisteredAccount pool baseBrowserCfg mbS3Conn resolveDriver acct =
  syncRegisteredAccountWithPacing Nothing pool baseBrowserCfg mbS3Conn 1500 resolveDriver acct

syncRegisteredAccountWithPacing ::
  Maybe DaemonHandle ->
  Pool ->
  BrowserConfig ->
  Maybe S3Conn ->
  Int ->
  (VendorId -> VendorDriver) ->
  ChatAccountRow ->
  IO AccountSyncSummary
syncRegisteredAccountWithPacing mbHandle pool baseBrowserCfg mbS3Conn pacingMs resolveDriver acct
  | acct.carVendor == GoogleAiMode = do
      startedAt <- getCurrentTime
      eiRunUid <- startSyncRun pool acct.carUid startedAt
      case eiRunUid of
        Left stErr ->
          pure (AccountSyncFailed acct (renderStoreError stErr))
        Right runUid -> do
          h <-
            case mbHandle of
              Just existing -> pure existing
              Nothing -> newDaemonHandle
          eiRun <- syncAiModeAccount h pool baseBrowserCfg mbS3Conn pacingMs acct
          finishedAt <- getCurrentTime
          case eiRun of
            Left (SyncAuthRequired _ reason) -> do
              _ <- recordAccountPollFailure pool acct.carUid AcctAuthRequired reason finishedAt
              _ <- finishSyncRun pool runUid finishedAt OutcomeAuthRequired zeroSyncRunCounts (Just reason)
              pure (AccountSyncFailed acct ("AUTH REQUIRED: " <> reason))
            Left syncErr -> do
              let errTxt = renderSyncError syncErr
                  runOutcome =
                    case syncErr of
                      SyncCdpError _ -> OutcomeCdpError
                      SyncAuthRequired _ _ -> OutcomeAuthRequired
                      SyncDriverError _ _ -> OutcomeDriverError
              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt
              _ <- finishSyncRun pool runUid finishedAt runOutcome zeroSyncRunCounts (Just errTxt)
              pure (AccountSyncFailed acct errTxt)
            Right aiRun -> do
              _ <- recordAccountPollOk pool acct.carUid finishedAt
              _ <- finishSyncRun pool runUid finishedAt OutcomeOk aiRun.amarCounts aiRun.amarFirstNonFatalError
              pure (AccountSyncBatchOk acct aiRun.amarCounts)
  | acct.carVendor == OpenAiChatGpt = do
      startedAt <- getCurrentTime
      eiRunUid <- startSyncRun pool acct.carUid startedAt
      case eiRunUid of
        Left stErr ->
          pure (AccountSyncFailed acct (renderStoreError stErr))
        Right runUid -> do
          h <-
            case mbHandle of
              Just existing -> pure existing
              Nothing -> newDaemonHandle
          eiRun <- syncOpenAiAccount h pool baseBrowserCfg mbS3Conn pacingMs acct
          finishedAt <- getCurrentTime
          case eiRun of
            Left (SyncAuthRequired _ reason) -> do
              _ <- recordAccountPollFailure pool acct.carUid AcctAuthRequired reason finishedAt
              _ <- finishSyncRun pool runUid finishedAt OutcomeAuthRequired zeroSyncRunCounts (Just reason)
              pure (AccountSyncFailed acct ("AUTH REQUIRED: " <> reason))
            Left syncErr -> do
              let errTxt = renderSyncError syncErr
                  runOutcome =
                    case syncErr of
                      SyncCdpError _ -> OutcomeCdpError
                      SyncAuthRequired _ _ -> OutcomeAuthRequired
                      SyncDriverError _ _ -> OutcomeDriverError
              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt
              _ <- finishSyncRun pool runUid finishedAt runOutcome zeroSyncRunCounts (Just errTxt)
              pure (AccountSyncFailed acct errTxt)
            Right oaiRun -> do
              _ <- recordAccountPollOk pool acct.carUid finishedAt
              _ <- finishSyncRun pool runUid finishedAt OutcomeOk oaiRun.oaarCounts oaiRun.oaarFirstNonFatalError
              pure (AccountSyncBatchOk acct oaiRun.oaarCounts)
  | acct.carVendor == AnthropicClaude = do
      startedAt <- getCurrentTime
      eiRunUid <- startSyncRun pool acct.carUid startedAt
      case eiRunUid of
        Left stErr ->
          pure (AccountSyncFailed acct (renderStoreError stErr))
        Right runUid -> do
          h <-
            case mbHandle of
              Just existing -> pure existing
              Nothing -> newDaemonHandle
          eiRun <- syncClaudeAccount h pool baseBrowserCfg mbS3Conn pacingMs acct
          finishedAt <- getCurrentTime
          case eiRun of
            Left (SyncAuthRequired _ reason) -> do
              _ <- recordAccountPollFailure pool acct.carUid AcctAuthRequired reason finishedAt
              _ <- finishSyncRun pool runUid finishedAt OutcomeAuthRequired zeroSyncRunCounts (Just reason)
              pure (AccountSyncFailed acct ("AUTH REQUIRED: " <> reason))
            Left syncErr -> do
              let errTxt = renderSyncError syncErr
                  runOutcome =
                    case syncErr of
                      SyncCdpError _ -> OutcomeCdpError
                      SyncAuthRequired _ _ -> OutcomeAuthRequired
                      SyncDriverError _ _ -> OutcomeDriverError
              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt
              _ <- finishSyncRun pool runUid finishedAt runOutcome zeroSyncRunCounts (Just errTxt)
              pure (AccountSyncFailed acct errTxt)
            Right clRun -> do
              _ <- recordAccountPollOk pool acct.carUid finishedAt
              _ <- finishSyncRun pool runUid finishedAt OutcomeOk clRun.carCounts clRun.carFirstNonFatalError
              pure (AccountSyncBatchOk acct clRun.carCounts)
  | otherwise = do
  startedAt <- getCurrentTime
  eiRunUid <- startSyncRun pool acct.carUid startedAt
  case eiRunUid of
    Left stErr ->
      pure (AccountSyncFailed acct (renderStoreError stErr))
    Right runUid -> do
      let tgt = accountToTarget acct
          drv = resolveDriver acct.carVendor
      eiBundle <- drv.interrogateTarget baseBrowserCfg tgt
      finishedAt <- getCurrentTime
      case eiBundle of
        Left (SyncAuthRequired _ reason) -> do
          _ <- recordAccountPollFailure pool acct.carUid AcctAuthRequired reason finishedAt
          _ <- finishSyncRun pool runUid finishedAt OutcomeAuthRequired zeroSyncRunCounts (Just reason)
          pure (AccountSyncFailed acct ("AUTH REQUIRED: " <> reason))

        Left syncErr -> do
          let errTxt = renderSyncError syncErr
              runOutcome =
                case syncErr of
                  SyncCdpError _ -> OutcomeCdpError
                  SyncAuthRequired _ _ -> OutcomeAuthRequired
                  SyncDriverError _ _ -> OutcomeDriverError
          _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt
          _ <- finishSyncRun pool runUid finishedAt runOutcome zeroSyncRunCounts (Just errTxt)
          pure (AccountSyncFailed acct errTxt)

        Right bundle -> do
          let probeConv = probeBundleToConversation acct bundle
          eiVault <-
            case mbS3Conn of
              Nothing -> pure (Right Nothing)
              Just s3Conn -> do
                let rawBytes = serializeBundleNdjson bundle
                fmap Just
                  <$> archiveRawCapture
                    pool
                    s3Conn
                    acct
                    (Just probeConv.ccVendorThreadId)
                    CaptureProbeBundle
                    (Just "application/x-ndjson")
                    finishedAt
                    rawBytes
          case eiVault of
            Left s3Err -> do
              let errTxt = "S3 raw vault error: " <> s3Err
              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt
              _ <- finishSyncRun pool runUid finishedAt OutcomeStorageError zeroSyncRunCounts (Just errTxt)
              pure (AccountSyncFailed acct errTxt)
            Right mbReceipt -> do
              let mbRawFk = fmap (\vr -> vr.vrRawRow.rorUid) mbReceipt
              eiUpsert <- upsertConversation pool acct.carUid mbRawFk probeConv
              case eiUpsert of
                Left stErr -> do
                  let errTxt = renderStoreError stErr
                  _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt
                  _ <- finishSyncRun pool runUid finishedAt OutcomeStorageError zeroSyncRunCounts (Just errTxt)
                  pure (AccountSyncFailed acct errTxt)
                Right report -> do
                  let counts =
                        case report.urOutcome of
                          ConvInserted ->
                            SyncRunCounts {srcDiscovered = 1, srcSkipped = 0, srcInserted = 1, srcUpdated = 0}
                          ConvUnchanged ->
                            SyncRunCounts {srcDiscovered = 1, srcSkipped = 1, srcInserted = 0, srcUpdated = 0}
                          ConvUpdated ->
                            SyncRunCounts {srcDiscovered = 1, srcSkipped = 0, srcInserted = 0, srcUpdated = 1}
                  _ <- recordAccountPollOk pool acct.carUid finishedAt
                  _ <- finishSyncRun pool runUid finishedAt OutcomeOk counts Nothing
                  pure (AccountSyncOk acct report mbReceipt)

-- | Convert a Milestone #1/#2 CDP 'InterrogationBundle' into a deterministic
-- 'CanonicalConversation' until vendor-specific decoders arrive in Milestones #3-#5.
probeBundleToConversation :: ChatAccountRow -> InterrogationBundle -> CanonicalConversation
probeBundleToConversation acct bundle =
  let rep = bundle.bundleReport
      titleTxt =
        if T.null (T.strip rep.reportPageTitle)
          then acct.carLabel
          else T.strip rep.reportPageTitle
      domBlock =
        CanonicalBlock
          { cbKind = BlockMarkdown
          , cbLanguage = Nothing
          , cbTitle = Just titleTxt
          , cbBodyText = bundle.bundleDomText
          , cbStructuredPayload =
              object
                [ "wire_frame_count" .= rep.reportWireFrameCount
                , "wire_bytes" .= rep.reportWireBytes
                , "dom_chars" .= rep.reportDomChars
                ]
          }
      msg =
        CanonicalMessage
          { cmVendorMsgId = Just ("probe:" <> rep.reportContentSha256)
          , cmVendorParentId = Nothing
          , cmRole = RoleAssistant
          , cmAuthorName = Just (vendorSlug acct.carVendor)
          , cmRemoteCreatedAt = Nothing
          , cmRemoteUpdatedAt = Just rep.reportCapturedAt
          , cmIsComplete = True
          , cmBlocks = [domBlock]
          , cmVendorMeta = object ["final_url" .= rep.reportFinalUrl]
          }
   in CanonicalConversation
        { ccVendor = acct.carVendor
        , ccVendorThreadId = "entry:" <> acct.carLabel
        , ccSourceUrl = rep.reportFinalUrl
        , ccTitle = titleTxt
        , ccRemoteCreatedAt = Nothing
        , ccRemoteUpdatedAt = Just rep.reportCapturedAt
        , ccActiveLeafVendorId = Nothing
        , ccMessages = [msg]
        , ccConversationMeta =
            object
              [ "mode" .= ("probe" :: Text)
              , "wire_frame_count" .= rep.reportWireFrameCount
              ]
        }

syncAccountsBatch ::
  DaemonHandle ->
  Pool ->
  BrowserConfig ->
  Maybe S3Conn ->
  Int ->
  (VendorId -> VendorDriver) ->
  Maybe Text ->
  Bool ->
  IO (Either Text [AccountSyncSummary])
syncAccountsBatch handle pool browserCfg mbS3Conn pacingMs resolveDriver mbSelector onlyDue = do
  eiReady <- verifySchemaReady pool
  case eiReady of
    Left err -> pure (Left err)
    Right () -> do
      now <- getCurrentTime
      eiAccounts <-
        case mbSelector of
          Just sel -> fmap (: []) <$> resolveAccountSelector pool sel
          Nothing
            | onlyDue -> listDueAccounts pool now
            | otherwise -> fmap (filter (.carEnabled)) <$> listAccounts pool
      case eiAccounts of
        Left stErr -> pure (Left (renderStoreError stErr))
        Right accounts -> Right <$> runSequential accounts
  where
    runSequential [] = pure []
    runSequential (acct : rest) = do
      halted <- isShutdownRequested handle
      if halted
        then pure []
        else do
          summary <- syncRegisteredAccountWithPacing (Just handle) pool browserCfg mbS3Conn pacingMs resolveDriver acct
          case rest of
            [] -> pure [summary]
            _ -> do
              interrupted <- sleepInterruptibleMs handle.shutdownVarDH pacingMs
              if interrupted
                then pure [summary]
                else (summary :) <$> runSequential rest

runDbDaemonLoop ::
  DaemonHandle ->
  Pool ->
  BrowserConfig ->
  Maybe S3Conn ->
  DaemonConfig ->
  (VendorId -> VendorDriver) ->
  Maybe Text ->
  IO ()
runDbDaemonLoop handle pool browserCfg mbS3Conn daemonCfg resolveDriver mbSelector =
  runDbDaemonLoopManaged handle pool browserCfg mbS3Conn daemonCfg defaultOpsConf Nothing resolveDriver mbSelector

runDbDaemonLoopManaged ::
  DaemonHandle ->
  Pool ->
  BrowserConfig ->
  Maybe S3Conn ->
  DaemonConfig ->
  OpsConfig ->
  Maybe AlertState ->
  (VendorId -> VendorDriver) ->
  Maybe Text ->
  IO ()
runDbDaemonLoopManaged handle pool browserCfg mbS3Conn daemonCfg opsCfg mbAlertState resolveDriver mbSelector = do
  hSetBuffering stdout LineBuffering
  putStrLn $
    "@[Daemon/DB] starting PostgreSQL account-driven loop (s3="
      <> maybe "disabled" (\c -> T.unpack c.bucketCn) mbS3Conn
      <> ", interval="
      <> show daemonCfg.pollIntervalSecDC
      <> "s, jitter=+/-"
      <> show daemonCfg.jitterSecDC
      <> "s"
      <> maybe "" (\s -> ", accountFilter=" <> T.unpack s) mbSelector
      <> maybe "" (\n -> ", maxCycles=" <> show n) daemonCfg.maxCyclesDC
      <> ")."
  go 1
  where
    go :: Int -> IO ()
    go cycleIdx = do
      halted <- isShutdownRequested handle
      if halted || reachedMax cycleIdx
        then putStrLn "@[Daemon/DB] stopped cleanly."
        else do
          let onlyDue = isNothing mbSelector
          let retryPol =
                defaultRetryPolicy
                  { rpMaxAttempts = max 1 opsCfg.maxRetryAttemptsOC
                  , rpBaseDelayMs = max 100 opsCfg.retryBaseDelayMsOC
                  }
              sleepRetry ms = do
                _ <- sleepInterruptibleMs handle.shutdownVarDH ms
                pure ()
          eiSummaries <-
            retryWithBackoff retryPol (const True) sleepRetry $
              syncAccountsBatch
                handle
                pool
                browserCfg
                mbS3Conn
                daemonCfg.threadPacingMsDC
                resolveDriver
                mbSelector
                onlyDue
          atomically (modifyTVar' handle.completedCyclesVarDH (+ 1))
          case eiSummaries of
            Left err ->
              putStrLn $ "@[Daemon/DB] cycle #" <> show cycleIdx <> " error: " <> T.unpack err
            Right [] ->
              putStrLn $ "@[Daemon/DB] cycle #" <> show cycleIdx <> ": 0 due accounts."
            Right summaries -> do
              putStrLn $
                "@[Daemon/DB] cycle #"
                  <> show cycleIdx
                  <> " processed "
                  <> show (length summaries)
                  <> " account(s):"
              mapM_ (putStrLn . T.unpack . ("  " <>) . renderAccountSyncSummary) summaries
              case mbAlertState of
                Nothing -> pure ()
                Just alertSt ->
                  mapM_
                    ( \s ->
                        case s of
                          AccountSyncFailed acct reason
                            | "AUTH REQUIRED:" `T.isPrefixOf` reason -> do
                                _ <-
                                  notifyAuthAlert
                                    alertSt
                                    opsCfg.alertCmdOC
                                    opsCfg.alertCooldownSecOC
                                    acct.carUid
                                    (vendorSlug acct.carVendor)
                                    acct.carLabel
                                    reason
                                pure ()
                          _ -> pure ()
                    )
                    summaries
          if reachedMax (cycleIdx + 1)
            then putStrLn $ "@[Daemon/DB] completed requested " <> show cycleIdx <> " cycle(s)."
            else do
              let sleepMs =
                    computeCycleDelayMs
                      daemonCfg.pollIntervalSecDC
                      daemonCfg.jitterSecDC
                      cycleIdx
              interrupted <- sleepInterruptibleMs handle.shutdownVarDH sleepMs
              if interrupted
                then putStrLn "@[Daemon/DB] interrupted during sleep; exiting."
                else go (cycleIdx + 1)

    reachedMax :: Int -> Bool
    reachedMax idx =
      case daemonCfg.maxCyclesDC of
        Nothing -> False
        Just maxN -> idx > maxN

renderAccountSyncSummary :: AccountSyncSummary -> Text
renderAccountSyncSummary summary =
  case summary of
    AccountSyncOk acct rep mbVr ->
      "[OK] account="
        <> acct.carLabel
        <> " ("
        <> vendorSlug acct.carVendor
        <> ", uid="
        <> T.pack (show acct.carUid)
        <> ") outcome="
        <> T.pack (show rep.urOutcome)
        <> " convUid="
        <> T.pack (show rep.urConversationUid)
        <> " msgs="
        <> T.pack (show rep.urTotalMessages)
        <> " (kept="
        <> T.pack (show rep.urKeptPrefixCount)
        <> ", ins="
        <> T.pack (show rep.urInsertedMessages)
        <> ", arch="
        <> T.pack (show rep.urArchivedMessages)
        <> ")"
        <> maybe "" (\vr -> " rawS3=" <> T.pack (show vr.vrOutcome)) mbVr
    AccountSyncBatchOk acct counts ->
      "[OK] account="
        <> acct.carLabel
        <> " ("
        <> vendorSlug acct.carVendor
        <> ", uid="
        <> T.pack (show acct.carUid)
        <> ") discovered="
        <> T.pack (show counts.srcDiscovered)
        <> " inserted="
        <> T.pack (show counts.srcInserted)
        <> " updated="
        <> T.pack (show counts.srcUpdated)
        <> " skipped="
        <> T.pack (show counts.srcSkipped)
    AccountSyncFailed acct reason ->
      "[FAIL] account="
        <> acct.carLabel
        <> " ("
        <> vendorSlug acct.carVendor
        <> ", uid="
        <> T.pack (show acct.carUid)
        <> "): "
        <> reason
