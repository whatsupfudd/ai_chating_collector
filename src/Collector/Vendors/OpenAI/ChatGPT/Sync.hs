{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.OpenAI.ChatGPT.Sync
  ( OpenAiThreadResult (..)
  , OpenAiAccountRun (..)
  , syncOpenAiAccount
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
import Collector.Infra.Store.ConvRepo
  ( listKnownThreadWatermarksByAccount
  , upsertConversation
  )
import Collector.Infra.Store.DeltaPlan (accountToTarget)
import Collector.Infra.Store.RawVault (VaultReceipt (..), archiveRawCapture)
import Collector.Infra.Store.Types
  ( SyncRunCounts (..)
  , UpsertOutcome (..)
  , UpsertReport (..)
  , renderStoreError
  )
import Collector.Orchestration.DaemonLoop
  ( DaemonHandle (..)
  , isShutdownRequested
  , sleepInterruptibleMs
  )
import Collector.Vendors.OpenAI.ChatGPT.Driver
  ( OpenAiThreadCapture (..)
  , captureOpenAiThread
  , discoverOpenAiConversations
  , selectOpenAiCandidates
  )
import Collector.Vendors.OpenAI.ChatGPT.Linearizer (linearizeOaiConversation)
import Collector.Vendors.OpenAI.ChatGPT.Types (OaiThreadSummary (..))
import Data.Text (Text)
import Hasql.Pool (Pool)
import S3.Types (S3Conn)

data OpenAiThreadResult = OpenAiThreadResult
  { oatrSummary :: OaiThreadSummary
  , oatrVaultReceipt :: Maybe VaultReceipt
  , oatrUpsertReport :: UpsertReport
  }
  deriving stock (Eq, Show)

data OpenAiAccountRun = OpenAiAccountRun
  { oaarDiscovered :: [OaiThreadSummary]
  , oaarSkippedByWatermark :: [OaiThreadSummary]
  , oaarResults :: [OpenAiThreadResult]
  , oaarCounts :: SyncRunCounts
  , oaarFirstNonFatalError :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Execute a complete incremental OpenAI ChatGPT sync pass for one registered
-- account:
--   1. Load known (vendor_thread_id -> remote_updated_at) watermarks from PG.
--   2. Discover conversations via /backend-api/conversations (detecting login
--      or Cloudflare Turnstile walls).
--   3. Zero-navigation skip for every thread whose update_time has not advanced.
--   4. For each new/modified thread: capture /backend-api/conversation/<uuid> ->
--      archive raw JSON in S3 -> linearize active branch -> upsert into PG.
syncOpenAiAccount ::
  DaemonHandle ->
  Pool ->
  BrowserConfig ->
  Maybe S3Conn ->
  Int ->
  ChatAccountRow ->
  IO (Either SyncError OpenAiAccountRun)
syncOpenAiAccount handle pool baseBrowserCfg mbS3Conn pacingMs acct = do
  eiWatermarks <- listKnownThreadWatermarksByAccount pool acct.carUid
  case eiWatermarks of
    Left stErr ->
      pure (Left (SyncDriverError OpenAiChatGpt (renderStoreError stErr)))
    Right watermarks -> do
      let tgt = accountToTarget acct
          effBrowserCfg = withTargetEndpoint baseBrowserCfg tgt
      eiTabOutcome <-
        withEphemeralTab effBrowserCfg $ \_ sess -> do
          eiDiscovered <- discoverOpenAiConversations sess effBrowserCfg acct.carEntryUrl
          case eiDiscovered of
            Left syncErr -> pure (Right (Left syncErr))
            Right discovered -> do
              let (candidates, skippedWatermark) = selectOpenAiCandidates watermarks discovered
              runRes <-
                processOpenAiCandidates
                  handle
                  pool
                  sess
                  effBrowserCfg
                  mbS3Conn
                  pacingMs
                  acct
                  discovered
                  skippedWatermark
                  candidates
              pure (Right runRes)
      pure $ case eiTabOutcome of
        Left cdpErr -> Left (SyncCdpError cdpErr)
        Right innerRes -> innerRes

processOpenAiCandidates ::
  DaemonHandle ->
  Pool ->
  CdpSession ->
  BrowserConfig ->
  Maybe S3Conn ->
  Int ->
  ChatAccountRow ->
  [OaiThreadSummary] ->
  [OaiThreadSummary] ->
  [OaiThreadSummary] ->
  IO (Either SyncError OpenAiAccountRun)
processOpenAiCandidates handle pool sess browserCfg mbS3Conn pacingMs acct discovered skippedWatermark =
  go [] 0 0 (fromIntegral (length skippedWatermark)) Nothing
  where
    go accRes insCnt updCnt skipCnt firstErr [] =
      pure . Right $
        OpenAiAccountRun
          { oaarDiscovered = discovered
          , oaarSkippedByWatermark = skippedWatermark
          , oaarResults = reverse accRes
          , oaarCounts =
              SyncRunCounts
                { srcDiscovered = fromIntegral (length discovered)
                , srcSkipped = skipCnt
                , srcInserted = insCnt
                , srcUpdated = updCnt
                }
          , oaarFirstNonFatalError = firstErr
          }
    go accRes insCnt updCnt skipCnt firstErr (summary : rest) = do
      halted <- isShutdownRequested handle
      if halted
        then go accRes insCnt updCnt skipCnt firstErr []
        else do
          eiCap <- captureOpenAiThread sess browserCfg summary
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
                        (Just summary.otsThreadId)
                        CaptureOaiJson
                        (Just "application/json")
                        cap.oatcCapturedAt
                        cap.oatcRawJson
              case eiVault of
                Left s3Err ->
                  pure (Left (SyncDriverError OpenAiChatGpt ("S3 raw vault error: " <> s3Err)))
                Right mbReceipt -> do
                  let canonicalConv =
                        linearizeOaiConversation
                          summary.otsThreadId
                          summary.otsUrl
                          cap.oatcWire
                      mbRawFk = fmap (\vr -> vr.vrRawRow.rorUid) mbReceipt
                  eiUpsert <- upsertConversation pool acct.carUid mbRawFk canonicalConv
                  case eiUpsert of
                    Left stErr ->
                      pure (Left (SyncDriverError OpenAiChatGpt (renderStoreError stErr)))
                    Right rep ->
                      let res =
                            OpenAiThreadResult
                              { oatrSummary = summary
                              , oatrVaultReceipt = mbReceipt
                              , oatrUpsertReport = rep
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
