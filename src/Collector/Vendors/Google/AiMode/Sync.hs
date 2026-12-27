{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.Google.AiMode.Sync
  ( AiModeThreadResult (..)
  , AiModeAccountRun (..)
  , syncAiModeAccount
  ) where

import Collector.Core.Config (BrowserConfig (..), withTargetEndpoint)
import Collector.Core.Model
  ( ChatAccountRow (..)
  , RawCaptureKind (..)
  , RawObjectRow (..)
  )
import Collector.Core.Types (SyncError (..), VendorId (..), renderSyncError)
import Collector.Infra.Browser.CdpClient (CdpSession)
import Collector.Infra.Browser.TabSession (withEphemeralTab)
import Collector.Infra.Store.ConvRepo (listKnownThreadIdsByAccount, upsertConversation)
import Collector.Infra.Store.DeltaPlan (accountToTarget)
import Collector.Infra.Store.RawVault (VaultReceipt (..), archiveRawCapture)
import Collector.Infra.Store.Types
  ( SyncRunCounts (..)
  , UpsertOutcome (..)
  , UpsertReport (..)
  , renderStoreError
  )
import Collector.Orchestration.DaemonLoop (DaemonHandle (..), isShutdownRequested, sleepInterruptibleMs)
import Collector.Vendors.Google.AiMode.Decoder (decodeFramesToConversation)
import Collector.Vendors.Google.AiMode.Driver
  ( AiModeThreadCapture (..)
  , captureAiModeThread
  , discoverAiModeSidebar
  , selectAiModeCandidates
  )
import Collector.Vendors.Google.AiMode.Types (AiModeSidebarThread (..))
import Data.Text (Text)
import Hasql.Pool (Pool)
import S3.Types (S3Conn)

data AiModeThreadResult = AiModeThreadResult
  { amtrThread :: AiModeSidebarThread
  , amtrVaultReceipt :: Maybe VaultReceipt
  , amtrUpsertReport :: UpsertReport
  }
  deriving stock (Eq, Show)

data AiModeAccountRun = AiModeAccountRun
  { amarDiscovered :: [AiModeSidebarThread]
  , amarSkippedOlder :: [AiModeSidebarThread]
  , amarResults :: [AiModeThreadResult]
  , amarCounts :: SyncRunCounts
  , amarFirstNonFatalError :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Execute a complete incremental Google Search AI Mode sync pass for one
-- registered account:
--   1. Load known vendor_thread_ids from PostgreSQL.
--   2. Discover sidebar threads via Chromium CDP (detecting Google auth walls).
--   3. Select top-K recent + unseen threads (skipping unchanged older threads).
--   4. For each candidate: capture wire+DOM -> archive raw .ndjson in S3 ->
--      decode to CanonicalConversation -> prefix-preserving upsert into PostgreSQL.
syncAiModeAccount ::
  DaemonHandle ->
  Pool ->
  BrowserConfig ->
  Maybe S3Conn ->
  Int ->
  ChatAccountRow ->
  IO (Either SyncError AiModeAccountRun)
syncAiModeAccount handle pool baseBrowserCfg mbS3Conn pacingMs acct = do
  eiKnown <- listKnownThreadIdsByAccount pool acct.carUid
  case eiKnown of
    Left stErr ->
      pure (Left (SyncDriverError GoogleAiMode (renderStoreError stErr)))
    Right knownIds -> do
      let tgt = accountToTarget acct
          effBrowserCfg = withTargetEndpoint baseBrowserCfg tgt
      eiTabOutcome <-
        withEphemeralTab effBrowserCfg $ \_ sess -> do
          eiDiscovered <- discoverAiModeSidebar sess effBrowserCfg acct.carEntryUrl
          case eiDiscovered of
            Left syncErr -> pure (Right (Left syncErr))
            Right discovered -> do
              let (candidates, skippedOlder) =
                    selectAiModeCandidates (fromIntegral acct.carTopKRecent) knownIds discovered
              runRes <-
                processCandidates
                  handle
                  pool
                  sess
                  effBrowserCfg
                  mbS3Conn
                  pacingMs
                  acct
                  discovered
                  skippedOlder
                  candidates
              pure (Right runRes)
      pure $ case eiTabOutcome of
        Left cdpErr -> Left (SyncCdpError cdpErr)
        Right innerRes -> innerRes

processCandidates ::
  DaemonHandle ->
  Pool ->
  CdpSession ->
  BrowserConfig ->
  Maybe S3Conn ->
  Int ->
  ChatAccountRow ->
  [AiModeSidebarThread] ->
  [AiModeSidebarThread] ->
  [AiModeSidebarThread] ->
  IO (Either SyncError AiModeAccountRun)
processCandidates handle pool sess browserCfg mbS3Conn pacingMs acct discovered skippedOlder =
  go [] 0 0 (fromIntegral (length skippedOlder)) Nothing
  where
    go accRes insCnt updCnt skipCnt firstErr [] =
      pure . Right $
        AiModeAccountRun
          { amarDiscovered = discovered
          , amarSkippedOlder = skippedOlder
          , amarResults = reverse accRes
          , amarCounts =
              SyncRunCounts
                { srcDiscovered = fromIntegral (length discovered)
                , srcSkipped = skipCnt
                , srcInserted = insCnt
                , srcUpdated = updCnt
                }
          , amarFirstNonFatalError = firstErr
          }
    go accRes insCnt updCnt skipCnt firstErr (thread : rest) = do
      halted <- isShutdownRequested handle
      if halted
        then go accRes insCnt updCnt skipCnt firstErr []
        else do
          eiCap <-
            captureAiModeThread
              sess
              browserCfg
              acct.carWirePattern
              acct.carDomSelector
              thread
          case eiCap of
            Left authErr@(SyncAuthRequired _ _) ->
              pure (Left authErr)
            Left nonAuthErr -> do
              let nextErr = firstJust firstErr (Just (renderSyncError nonAuthErr))
              paceAndContinue accRes insCnt updCnt (skipCnt + 1) nextErr rest
            Right cap -> do
              eiVault <-
                case mbS3Conn of
                  Nothing -> pure (Right Nothing)
                  Just s3Conn ->
                    fmap Just
                      <$> archiveRawCapture
                        pool
                        s3Conn
                        acct
                        (Just thread.amstThreadId)
                        CaptureNdjsonBundle
                        (Just "application/x-ndjson")
                        cap.amtcCapturedAt
                        cap.amtcRawNdjson
              case eiVault of
                Left s3Err ->
                  pure (Left (SyncDriverError GoogleAiMode ("S3 raw vault error: " <> s3Err)))
                Right mbReceipt ->
                  case decodeFramesToConversation thread.amstThreadId cap.amtcFinalUrl thread.amstTitle cap.amtcFrames of
                    Nothing -> do
                      let nextErr = firstJust firstErr (Just ("No AI Mode turns decoded for " <> thread.amstThreadId))
                      paceAndContinue accRes insCnt updCnt (skipCnt + 1) nextErr rest
                    Just canonicalConv -> do
                      let mbRawFk = fmap (\vr -> vr.vrRawRow.rorUid) mbReceipt
                      eiUpsert <- upsertConversation pool acct.carUid mbRawFk canonicalConv
                      case eiUpsert of
                        Left stErr ->
                          pure (Left (SyncDriverError GoogleAiMode (renderStoreError stErr)))
                        Right rep ->
                          let res =
                                AiModeThreadResult
                                  { amtrThread = thread
                                  , amtrVaultReceipt = mbReceipt
                                  , amtrUpsertReport = rep
                                  }
                              (ins', upd', skip') =
                                case rep.urOutcome of
                                  ConvInserted -> (insCnt + 1, updCnt, skipCnt)
                                  ConvUpdated -> (insCnt, updCnt + 1, skipCnt)
                                  ConvUnchanged -> (insCnt, updCnt, skipCnt + 1)
                           in paceAndContinue (res : accRes) ins' upd' skip' firstErr rest

    paceAndContinue accRes insCnt updCnt skipCnt firstErr rest =
      case rest of
        [] -> go accRes insCnt updCnt skipCnt firstErr []
        _ -> do
          interrupted <- sleepInterruptibleMs handle.shutdownVarDH pacingMs
          if interrupted
            then go accRes insCnt updCnt skipCnt firstErr []
            else go accRes insCnt updCnt skipCnt firstErr rest

    firstJust (Just x) _ = Just x
    firstJust Nothing y = y
