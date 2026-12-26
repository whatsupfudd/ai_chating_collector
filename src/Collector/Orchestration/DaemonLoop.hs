{-# LANGUAGE DerivingStrategies #-}

module Collector.Orchestration.DaemonLoop
  ( TargetOutcome (..)
  , CycleSummary (..)
  , DaemonHandle (..)
  , newDaemonHandle
  , requestShutdown
  , isShutdownRequested
  , installSignalHandlers
  , sleepInterruptibleMs
  , computeCycleDelayMs
  , runSingleCycle
  , runDaemonLoop
  , renderCycleSummary
  ) where

import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..))
import Collector.Core.Provider (VendorDriver (..))
import Collector.Core.Types
  ( AccountTarget (..)
  , CdpError
  , InterrogationBundle (..)
  , InterrogationReport (..)
  , SyncError
  , VendorId
  , renderCdpError
  , renderSyncError
  , vendorSlug
  )
import Collector.Infra.Browser.CdpClient (BrowserVersionInfo (..), getBrowserVersion)
import Control.Concurrent.STM
  ( TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , readTVar
  , registerDelay
  , retry
  , writeTVar
  )
import Control.Monad (void)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import qualified System.Posix.Signals as Sig

data TargetOutcome
  = TargetSuccess InterrogationBundle
  | TargetFailure AccountTarget SyncError
  deriving stock (Eq, Show)

data CycleSummary = CycleSummary
  { cycleIndexCS :: Int
  , cycleStartedAtCS :: UTCTime
  , cycleFinishedAtCS :: UTCTime
  , cycleBrowserVersionCS :: Text
  , cycleOutcomesCS :: [TargetOutcome]
  }
  deriving stock (Eq, Show)

data DaemonHandle = DaemonHandle
  { shutdownVarDH :: TVar Bool
  , completedCyclesVarDH :: TVar Int
  }

newDaemonHandle :: IO DaemonHandle
newDaemonHandle =
  DaemonHandle <$> newTVarIO False <*> newTVarIO 0

requestShutdown :: DaemonHandle -> IO ()
requestShutdown h = atomically $ writeTVar h.shutdownVarDH True

isShutdownRequested :: DaemonHandle -> IO Bool
isShutdownRequested h = atomically $ readTVar h.shutdownVarDH

installSignalHandlers :: DaemonHandle -> IO ()
installSignalHandlers h = do
  let onSignal = do
        putStrLn "@[Daemon] shutdown signal received; finishing current step..."
        requestShutdown h
  void $ Sig.installHandler Sig.sigINT (Sig.Catch onSignal) Nothing
  void $ Sig.installHandler Sig.sigTERM (Sig.Catch onSignal) Nothing

sleepInterruptibleMs :: TVar Bool -> Int -> IO Bool
sleepInterruptibleMs shutdownVar delayMs
  | delayMs <= 0 = atomically (readTVar shutdownVar)
  | otherwise = do
      timer <- registerDelay (delayMs * 1000)
      atomically $ do
        halted <- readTVar shutdownVar
        if halted
          then pure True
          else do
            expired <- readTVar timer
            if expired then pure False else retry

computeCycleDelayMs :: Int -> Int -> Int -> Int
computeCycleDelayMs baseSec jitterSec cycleIdx =
  let baseMs = max 0 baseSec * 1000
      jitBound = max 0 jitterSec * 1000
      offsetMs =
        if jitBound == 0
          then 0
          else
            let spanMs = 2 * jitBound + 1
                raw = (cycleIdx * 7919 + 104729) `mod` spanMs
             in raw - jitBound
   in max 0 (baseMs + offsetMs)

runSingleCycle ::
  DaemonHandle ->
  Int ->
  BrowserConfig ->
  Int ->
  (VendorId -> VendorDriver) ->
  [AccountTarget] ->
  IO (Either CdpError CycleSummary)
runSingleCycle handle cycleIdx browserCfg pacingMs resolveDriver targets = do
  startedAt <- getCurrentTime
  eiVer <- getBrowserVersion browserCfg
  case eiVer of
    Left err -> pure $ Left err
    Right verInfo -> do
      outcomes <- interrogateAll targets
      finishedAt <- getCurrentTime
      atomically $ modifyTVar' handle.completedCyclesVarDH (+ 1)
      pure . Right $
        CycleSummary
          { cycleIndexCS = cycleIdx
          , cycleStartedAtCS = startedAt
          , cycleFinishedAtCS = finishedAt
          , cycleBrowserVersionCS = verInfo.browserNameBV
          , cycleOutcomesCS = outcomes
          }
  where
    interrogateAll :: [AccountTarget] -> IO [TargetOutcome]
    interrogateAll [] = pure []
    interrogateAll (tgt : rest) = do
      halted <- isShutdownRequested handle
      if halted
        then pure []
        else do
          let drv = resolveDriver tgt.targetVendor
          eiBundle <- drv.interrogateTarget browserCfg tgt
          let outcome =
                case eiBundle of
                  Right bundle -> TargetSuccess bundle
                  Left syncErr -> TargetFailure tgt syncErr
          case rest of
            [] -> pure [outcome]
            _ -> do
              interrupted <- sleepInterruptibleMs handle.shutdownVarDH pacingMs
              if interrupted
                then pure [outcome]
                else (outcome :) <$> interrogateAll rest

runDaemonLoop ::
  DaemonHandle ->
  BrowserConfig ->
  DaemonConfig ->
  (VendorId -> VendorDriver) ->
  [AccountTarget] ->
  IO [CycleSummary]
runDaemonLoop handle browserCfg daemonCfg resolveDriver targets = do
  hSetBuffering stdout LineBuffering
  putStrLn $
    "@[Daemon] starting loop ("
      <> show (length targets)
      <> " configured target(s), interval="
      <> show daemonCfg.pollIntervalSecDC
      <> "s, jitter=+/-"
      <> show daemonCfg.jitterSecDC
      <> "s"
      <> maybe "" (\n -> ", maxCycles=" <> show n) daemonCfg.maxCyclesDC
      <> ")."
  go 1 []
  where
    go :: Int -> [CycleSummary] -> IO [CycleSummary]
    go cycleIdx acc = do
      halted <- isShutdownRequested handle
      if halted || reachedMax cycleIdx
        then do
          putStrLn $ "@[Daemon] stopped cleanly after " <> show (length acc) <> " cycle(s)."
          pure (reverse acc)
        else do
          eiSummary <-
            runSingleCycle
              handle
              cycleIdx
              browserCfg
              daemonCfg.threadPacingMsDC
              resolveDriver
              targets
          nextAcc <-
            case eiSummary of
              Left cdpErr -> do
                putStrLn $
                  "@[Daemon] cycle #"
                    <> show cycleIdx
                    <> " browser check failed: "
                    <> T.unpack (renderCdpError cdpErr)
                pure acc
              Right summary -> do
                putStrLn (T.unpack (renderCycleSummary summary))
                pure (summary : acc)
          if reachedMax (cycleIdx + 1)
            then do
              putStrLn $ "@[Daemon] completed requested " <> show cycleIdx <> " cycle(s)."
              pure (reverse nextAcc)
            else do
              let sleepMs =
                    computeCycleDelayMs
                      daemonCfg.pollIntervalSecDC
                      daemonCfg.jitterSecDC
                      cycleIdx
              interrupted <- sleepInterruptibleMs handle.shutdownVarDH sleepMs
              if interrupted
                then do
                  putStrLn "@[Daemon] interrupted during sleep; exiting."
                  pure (reverse nextAcc)
                else go (cycleIdx + 1) nextAcc

    reachedMax :: Int -> Bool
    reachedMax idx =
      case daemonCfg.maxCyclesDC of
        Nothing -> False
        Just maxN -> idx > maxN

renderCycleSummary :: CycleSummary -> Text
renderCycleSummary cs =
  let okCount = length [() | TargetSuccess _ <- cs.cycleOutcomesCS]
      errCount = length [() | TargetFailure _ _ <- cs.cycleOutcomesCS]
      header =
        "@[Daemon] cycle #"
          <> T.pack (show cs.cycleIndexCS)
          <> " ["
          <> cs.cycleBrowserVersionCS
          <> "] ok="
          <> T.pack (show okCount)
          <> " failed="
          <> T.pack (show errCount)
      linesOut = map renderOutcome cs.cycleOutcomesCS
   in T.intercalate "\n" (header : linesOut)
  where
    renderOutcome :: TargetOutcome -> Text
    renderOutcome out =
      case out of
        TargetSuccess b ->
          let r = b.bundleReport
           in "  [OK] "
                <> r.reportTargetId
                <> " ("
                <> vendorSlug r.reportVendor
                <> ") title="
                <> T.pack (show r.reportPageTitle)
                <> " wireFrames="
                <> T.pack (show r.reportWireFrameCount)
                <> " wireBytes="
                <> T.pack (show r.reportWireBytes)
                <> " domChars="
                <> T.pack (show r.reportDomChars)
                <> " sha256="
                <> T.take 16 r.reportContentSha256
                <> " elapsed="
                <> T.pack (show r.reportElapsedMs)
                <> "ms"
        TargetFailure tgt err ->
          "  [FAIL] "
            <> tgt.targetId
            <> " ("
            <> vendorSlug tgt.targetVendor
            <> "): "
            <> renderSyncError err
