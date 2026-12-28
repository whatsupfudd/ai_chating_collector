{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.Anthropic.Claude.Sync
  ( ClaudeThreadResult (..)
  , ClaudeAccountRun (..)
  , syncClaudeAccount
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
import Collector.Vendors.Anthropic.Claude.Driver
  ( ClaudeCaptureOutcome (..)
  , ClaudeDiscovery (..)
  , ClaudeThreadCapture (..)
  , captureClaudeThreadWithOrg
  , discoverClaudeConversationsWithOrg
  , selectClaudeCandidates
  )
import Collector.Vendors.Anthropic.Claude.Linearizer (linearizeClaudeConversation)
import Collector.Vendors.Anthropic.Claude.Types (ClaudeThreadSummary (..))
import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text as T
import Hasql.Pool (Pool)
import S3.Types (S3Conn)

data ClaudeThreadResult = ClaudeThreadResult
  { ctrSummary :: ClaudeThreadSummary
  , ctrVaultReceipt :: Maybe VaultReceipt
  , ctrUpsertReport :: UpsertReport
  }
  deriving stock (Eq, Show)

data ClaudeAccountRun = ClaudeAccountRun
  { carDiscovered :: [ClaudeThreadSummary]
  , carSkippedByWatermark :: [ClaudeThreadSummary]
  , carResults :: [ClaudeThreadResult]
  , carCounts :: SyncRunCounts
  , carFirstNonFatalError :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Execute a complete incremental Anthropic Claude sync pass for one
-- registered account:
--   1. Load known (vendor_thread_id -> remote_updated_at) watermarks from PG.
--   2. Resolve org UUID once and fetch /chat_conversations in-page.
--   3. Zero-navigation skip for every thread whose ISO updated_at is unchanged.
--   4. Fetch candidate threads in-page reusing the org UUID, with HTTP 429
--      Retry-After backoff, adaptive pacing, and graceful early stop if rate
--      limiting persists.
syncClaudeAccount ::
  DaemonHandle ->
  Pool ->
  BrowserConfig ->
  Maybe S3Conn ->
  Int ->
  ChatAccountRow ->
  IO (Either SyncError ClaudeAccountRun)
syncClaudeAccount handle pool baseBrowserCfg mbS3Conn pacingMs acct = do
  eiWatermarks <- listKnownThreadWatermarksByAccount pool acct.carUid
  case eiWatermarks of
    Left stErr ->
      pure (Left (SyncDriverError AnthropicClaude (renderStoreError stErr)))
    Right watermarks -> do
      let tgt = accountToTarget acct
          effBrowserCfg = withTargetEndpoint baseBrowserCfg tgt
      eiTabOutcome <-
        withEphemeralTab effBrowserCfg $ \_ sess -> do
          eiDiscovered <- discoverClaudeConversationsWithOrg sess effBrowserCfg acct.carEntryUrl
          case eiDiscovered of
            Left syncErr -> pure (Right (Left syncErr))
            Right disc -> do
              let discovered = disc.cdThreads
                  (candidates, skippedWatermark) = selectClaudeCandidates watermarks discovered
              runRes <-
                processClaudeCandidates
                  handle
                  pool
                  sess
                  effBrowserCfg
                  mbS3Conn
                  disc.cdOrgId
                  (max 0 pacingMs)
                  acct
                  discovered
                  skippedWatermark
                  candidates
              pure (Right runRes)
      pure $ case eiTabOutcome of
        Left cdpErr -> Left (SyncCdpError cdpErr)
        Right innerRes -> innerRes

processClaudeCandidates ::
  DaemonHandle ->
  Pool ->
  CdpSession ->
  BrowserConfig ->
  Maybe S3Conn ->
  Maybe Text ->
  Int ->
  ChatAccountRow ->
  [ClaudeThreadSummary] ->
  [ClaudeThreadSummary] ->
  [ClaudeThreadSummary] ->
  IO (Either SyncError ClaudeAccountRun)
processClaudeCandidates handle pool sess browserCfg mbS3Conn mbOrgId basePacingMs acct discovered skippedWatermark =
  go [] 0 0 (fromIntegral (length skippedWatermark)) Nothing basePacingMs
  where
    maxRateLimitRetries :: Int
    maxRateLimitRetries = 2

    buildRun :: [ClaudeThreadResult] -> Int32 -> Int32 -> Int32 -> Maybe Text -> ClaudeAccountRun
    buildRun accRes insCnt updCnt skipCnt firstErr =
      ClaudeAccountRun
        { carDiscovered = discovered
        , carSkippedByWatermark = skippedWatermark
        , carResults = reverse accRes
        , carCounts =
            SyncRunCounts
              { srcDiscovered = fromIntegral (length discovered)
              , srcSkipped = skipCnt
              , srcInserted = insCnt
              , srcUpdated = updCnt
              }
        , carFirstNonFatalError = firstErr
        }

    go accRes insCnt updCnt skipCnt firstErr _ [] =
      pure (Right (buildRun accRes insCnt updCnt skipCnt firstErr))
    go accRes insCnt updCnt skipCnt firstErr curPacingMs (summary : rest) = do
      halted <- isShutdownRequested handle
      if halted
        then
          let remaining = fromIntegral (1 + length rest) :: Int32
           in pure (Right (buildRun accRes insCnt updCnt (skipCnt + remaining) firstErr))
        else do
          (outcome, saw429) <- captureWithRateLimitRetry 0 False summary
          case outcome of
            ClaudeCaptureError authErr@(SyncAuthRequired _ _) ->
              pure (Left authErr)

            ClaudeRateLimited _ rateMsg -> do
              let remainingCount = 1 + length rest
                  deferredNote =
                    rateMsg
                      <> "; gracefully stopping pass and deferring "
                      <> T.pack (show remainingCount)
                      <> " remaining thread(s) to the next sync cycle."
              putStrLn $ "@[Claude] " <> T.unpack deferredNote
              pure
                ( Right
                    ( buildRun
                        accRes
                        insCnt
                        updCnt
                        (skipCnt + fromIntegral remainingCount)
                        (firstJust firstErr (Just deferredNote))
                    )
                )

            ClaudeCaptureError nonAuthErr -> do
              let errTxt = renderSyncError nonAuthErr
              putStrLn $ "@[Claude] thread " <> T.unpack summary.ctsThreadId <> " failed: " <> T.unpack errTxt
              let nextErr = firstJust firstErr (Just errTxt)
              paceAndContinue accRes insCnt updCnt (skipCnt + 1) nextErr curPacingMs rest

            ClaudeCaptured cap -> do
              eiVault <-
                case mbS3Conn of
                  Nothing -> pure (Right Nothing)
                  Just s3Conn ->
                    fmap Just
                      <$> archiveRawCapture
                        pool
                        s3Conn
                        acct
                        (Just summary.ctsThreadId)
                        CaptureClaudeJson
                        (Just "application/json")
                        cap.ctcCapturedAt
                        cap.ctcRawJson
              case eiVault of
                Left s3Err ->
                  pure (Left (SyncDriverError AnthropicClaude ("S3 raw vault error: " <> s3Err)))
                Right mbReceipt -> do
                  let canonicalConv = linearizeClaudeConversation summary.ctsUrl cap.ctcWire
                      mbRawFk = fmap (\vr -> vr.vrRawRow.rorUid) mbReceipt
                  eiUpsert <- upsertConversation pool acct.carUid mbRawFk canonicalConv
                  case eiUpsert of
                    Left stErr ->
                      pure (Left (SyncDriverError AnthropicClaude (renderStoreError stErr)))
                    Right rep ->
                      let res =
                            ClaudeThreadResult
                              { ctrSummary = summary
                              , ctrVaultReceipt = mbReceipt
                              , ctrUpsertReport = rep
                              }
                          (ins', upd', skip') =
                            case rep.urOutcome of
                              ConvInserted -> (insCnt + 1, updCnt, skipCnt)
                              ConvUpdated -> (insCnt, updCnt + 1, skipCnt)
                              ConvUnchanged -> (insCnt, updCnt, skipCnt + 1)
                          nextPacing =
                            if saw429
                              then min 10000 (max 3000 (curPacingMs * 2))
                              else curPacingMs
                       in paceAndContinue (res : accRes) ins' upd' skip' firstErr nextPacing rest

    captureWithRateLimitRetry :: Int -> Bool -> ClaudeThreadSummary -> IO (ClaudeCaptureOutcome, Bool)
    captureWithRateLimitRetry retryIdx saw429 summary = do
      outcome <- captureClaudeThreadWithOrg sess browserCfg mbOrgId summary
      case outcome of
        ClaudeRateLimited mbRetrySec msg
          | retryIdx < maxRateLimitRetries -> do
              let defaultWaitSec = 15 * (2 ^ retryIdx)
                  waitSec = max 5 (min 120 (maybe defaultWaitSec id mbRetrySec))
              putStrLn $
                "@[Claude] "
                  <> T.unpack msg
                  <> "; backing off "
                  <> show waitSec
                  <> "s (retry "
                  <> show (retryIdx + 1)
                  <> "/"
                  <> show maxRateLimitRetries
                  <> ")..."
              interrupted <- sleepInterruptibleMs handle.shutdownVarDH (waitSec * 1000)
              if interrupted
                then pure (ClaudeRateLimited mbRetrySec "Interrupted during HTTP 429 backoff", True)
                else captureWithRateLimitRetry (retryIdx + 1) True summary
        other -> pure (other, saw429)

    paceAndContinue accRes insCnt updCnt skipCnt firstErr curPacingMs rest =
      case rest of
        [] -> go accRes insCnt updCnt skipCnt firstErr curPacingMs []
        _ -> do
          interrupted <- sleepInterruptibleMs handle.shutdownVarDH curPacingMs
          if interrupted
            then
              let remaining = fromIntegral (length rest) :: Int32
               in pure (Right (buildRun accRes insCnt updCnt (skipCnt + remaining) firstErr))
            else go accRes insCnt updCnt skipCnt firstErr curPacingMs rest

    firstJust (Just x) _ = Just x
    firstJust Nothing y = y
