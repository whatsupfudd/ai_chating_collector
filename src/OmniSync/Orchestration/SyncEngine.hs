module OmniSync.Orchestration.SyncEngine (runSyncCycle) where

import Control.Monad (forM_)
import Data.Text (Text)
import OmniSync.Core.OaiIr (OaiConversation, computeConversationHash)
import OmniSync.Core.Provider (ProviderAdapter (..))
import OmniSync.Core.Types (SyncError (..), ThreadSummary (..))
import OmniSync.Infra.Browser.CdpClient (CdpEnv)
import OmniSync.Infra.Sink.DocimpEmitter (emitToDocimp)
import OmniSync.Infra.State.ManifestStore (Manifest, isUnchangedByTimestamp, isUnchangedByHash, recordSync)

runSyncCycle :: CdpEnv -> FilePath -> [ProviderAdapter] -> Manifest -> IO Manifest
runSyncCycle env outDir adapters initialManifest =
  foldMProviders initialManifest adapters $ \manifest adapter -> do
    authRes <- checkSession adapter env
    case authRes of
      Left (AuthChallengeDetected v reason) -> do
        -- Log / notify operator to attach via Xpra HTML5 or VNC; skip vendor cleanly
        putStrLn $ "[AUTH REQUIRED] " <> show v <> ": " <> show reason
        pure manifest
      Left err -> do
        putStrLn $ "[ERROR] " <> show err
        pure manifest
      Right () -> do
        eSummaries <- discoverThreads adapter env
        case eSummaries of
          Left _ -> pure manifest
          Right summaries ->
            foldMThreads manifest summaries $ \m summary -> do
              -- Fast-path skip for REST vendors (OpenAI / Claude) using update_time
              if isUnchangedByTimestamp m summary
                then pure m
                else do
                  eConv <- fetchAndNormalize adapter env summary
                  case eConv of
                    Left _ -> pure m
                    Right conv -> do
                      let digest = computeConversationHash conv
                      if isUnchangedByHash m summary digest
                        then pure m
                        else do
                          emittedFile <- emitToDocimp outDir conv
                          recordSync m summary digest emittedFile
