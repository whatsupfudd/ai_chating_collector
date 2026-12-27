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
  ( ClaudeThreadCapture (..)
  , captureClaudeThread
  , discoverClaudeConversations
  , selectClaudeCandidates
  )
import Collector.Vendors.Anthropic.Claude.Linearizer (linearizeClaudeConversation)
import Collector.Vendors.Anthropic.Claude.Types (ClaudeThreadSummary (..))
import Data.Text (Text)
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
--   2. Discover org + chat_conversations via CDP (detecting Cloudflare/login).
--   3. Zero-navigation skip for every thread whose ISO updated_at is unchanged.
--   4. For each new/modified thread: capture full tree -> archive raw JSON in
--      S3 (CaptureClaudeJson) -> linearize active branch -> upsert into PG.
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
          eiDiscovered <- discoverClaudeConversations sess effBrowserCfg acct.carEntryUrl
          case eiDiscovered of
            Left syncErr -> pure (Right (Left syncErr))
            Right discovered -> do
              let (candidates, skippedWatermark) = selectClaudeCandidates watermarks discovered
              runRes <-
                processClaudeCandidates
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

processClaudeCandidates ::
  DaemonHandle ->
  Pool ->
  CdpSession ->
  BrowserConfig ->
  Maybe S3Conn ->
  Int ->
  ChatAccountRow ->
  [ClaudeThreadSummary] ->
  [ClaudeThreadSummary] ->
  [ClaudeThreadSummary] ->
  IO (Either SyncError ClaudeAccountRun)
processClaudeCandidates handle pool sess browserCfg mbS3Conn pacingMs acct discovered skippedWatermark =
  go [] 0 0 (fromIntegral (length skippedWatermark)) Nothing
  where
    go accRes insCnt updCnt skipCnt firstErr [] =
      pure . Right $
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
    go accRes insCnt updCnt skipCnt firstErr (summary : rest) = do
      halted <- isShutdownRequested handle
      if halted
        then go accRes insCnt updCnt skipCnt firstErr []
        else do
          eiCap <- captureClaudeThread sess browserCfg summary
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
