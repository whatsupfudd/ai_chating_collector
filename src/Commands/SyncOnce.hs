module Commands.SyncOnce
  ( syncOnceCmd
  ) where

import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), toAccountTarget)
import Collector.Core.Types (AccountTarget (..), VendorId (..), renderCdpError)
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Orchestration.DaemonLoop
  ( newDaemonHandle
  , renderCycleSummary
  , runSingleCycle
  )
import Collector.Vendors.Probe.Driver (driverForVendor)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Options.Cli (SyncOnceCliOpts (..))
import qualified Options.Runtime as Rto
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

  if null targets
    then do
      putStrLn "@[syncOnceCmd] no target specified. Pass --url <URL> or configure daemon.targets in config.yaml."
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
