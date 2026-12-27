module Commands.SyncOnce
  ( syncOnceCmd
  ) where

import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), toAccountTarget)
import Collector.Core.Types (AccountTarget (..), VendorId (..), renderCdpError)
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Orchestration.AccountSync
  ( AccountSyncSummary (..)
  , renderAccountSyncSummary
  , syncAccountsBatch
  )
import Collector.Orchestration.DaemonLoop
  ( newDaemonHandle
  , renderCycleSummary
  , runSingleCycle
  )
import Collector.Vendors.Probe.Driver (driverForVendor)
import Control.Monad (when)
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Options.Cli (SyncOnceCliOpts (..))
import qualified Options.Runtime as Rto
import qualified S3.S3Ops as S3Ops
import System.Exit (exitFailure)

syncOnceCmd :: SyncOnceCliOpts -> Rto.RunOptions -> IO ()
syncOnceCmd cliOpts rtOpts = do
  let baseBrowser = rtOpts.browserConf
      browserCfg =
        baseBrowser
          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostSCO
          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortSCO
          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchSCO
          }
      targets =
        case cliOpts.targetUrlSCO of
          Just adHocUrl ->
            [ AccountTarget
                { targetId = "cli-adhoc"
                , targetLabel = "CLI Ad-Hoc Target"
                , targetVendor = ProbeVendor
                , targetUrl = adHocUrl
                , targetCdpHost = cliOpts.cdpHostSCO
                , targetCdpPort = cliOpts.cdpPortSCO
                , targetWirePattern = cliOpts.wirePatternSCO
                , targetDomSelector = fromMaybe "main, #rcnt, body" cliOpts.domSelectorSCO
                }
            ]
          Nothing -> map toAccountTarget rtOpts.daemonConf.targetsDC

  let mbS3Conn = fmap S3Ops.makeS3Conn rtOpts.s3store
  if cliOpts.fromDbSCO
    then do
      handle <- newDaemonHandle
      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool ->
        withManagedBrowser browserCfg $ do
          eiSummaries <-
            syncAccountsBatch
              handle
              pool
              browserCfg
              mbS3Conn
              rtOpts.daemonConf.threadPacingMsDC
              driverForVendor
              cliOpts.accountFilterSCO
              False
          case eiSummaries of
            Left err -> do
              putStrLn $ "@[syncOnceCmd/DB] failed: " <> T.unpack err
              exitFailure
            Right [] ->
              putStrLn "@[syncOnceCmd/DB] 0 enabled accounts matched."
            Right summaries -> do
              mapM_ (putStrLn . T.unpack . renderAccountSyncSummary) summaries
              let anyFailed = any (\s -> case s of AccountSyncFailed _ _ -> True; AccountSyncOk {} -> False; AccountSyncBatchOk {} -> False) summaries
              when anyFailed exitFailure
    else if null targets
    then do
      putStrLn "@[syncOnceCmd] no target specified. Pass --url <URL>, --from-db, or configure daemon.targets in config.yaml."
      exitFailure
    else do
      handle <- newDaemonHandle
      withManagedBrowser browserCfg $ do
        eiSummary <-
          runSingleCycle
            handle
            1
            browserCfg
            rtOpts.daemonConf.threadPacingMsDC
            driverForVendor
            targets
        case eiSummary of
          Left err -> do
            putStrLn $ "@[syncOnceCmd] failed: " <> T.unpack (renderCdpError err)
            exitFailure
          Right summary ->
            putStrLn (T.unpack (renderCycleSummary summary))
