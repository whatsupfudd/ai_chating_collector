module Commands.Daemon
  ( daemonCmd
  ) where

import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), toAccountTarget)
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Orchestration.DaemonLoop
  ( installSignalHandlers
  , newDaemonHandle
  , runDaemonLoop
  )
import Collector.Vendors.Probe.Driver (driverForVendor)
import Control.Monad (when)
import Options.Cli (DaemonCliOpts (..))
import qualified Options.Runtime as Rto

daemonCmd :: DaemonCliOpts -> Rto.RunOptions -> IO ()
daemonCmd cliOpts rtOpts = do
  let baseBrowser = rtOpts.browserConf
      browserCfg =
        baseBrowser
          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostDCO
          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortDCO
          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchDCO
          }
      baseDaemon = rtOpts.daemonConf
      daemonCfg =
        baseDaemon
          { pollIntervalSecDC = maybe baseDaemon.pollIntervalSecDC id cliOpts.intervalSecDCO
          , maxCyclesDC =
              case cliOpts.cyclesDCO of
                Just n -> Just n
                Nothing -> baseDaemon.maxCyclesDC
          }
      targets = map toAccountTarget daemonCfg.targetsDC

  when (null targets) $
    putStrLn "@[daemonCmd] note: no targets configured under 'daemon.targets' in config.yaml; polling browser health only."

  handle <- newDaemonHandle
  installSignalHandlers handle
  withManagedBrowser browserCfg $ do
    _ <- runDaemonLoop handle browserCfg daemonCfg driverForVendor targets
    pure ()
