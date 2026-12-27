module Commands.Daemon
  ( daemonCmd
  ) where

import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), toAccountTarget)
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Orchestration.AccountSync (runDbDaemonLoop)
import Collector.Orchestration.DaemonLoop
  ( installSignalHandlers
  , newDaemonHandle
  , runDaemonLoop
  )
import Collector.Vendors.Probe.Driver (driverForVendor)
import Control.Monad (when)
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import Options.Cli (DaemonCliOpts (..))
import qualified Options.Runtime as Rto
import qualified S3.S3Ops as S3Ops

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

  handle <- newDaemonHandle
  installSignalHandlers handle
  let mbS3Conn = fmap S3Ops.makeS3Conn rtOpts.s3store
  if cliOpts.fromDbDCO
    then
      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool ->
        withManagedBrowser browserCfg $
          runDbDaemonLoop handle pool browserCfg mbS3Conn daemonCfg driverForVendor cliOpts.accountFilterDCO
    else do
      when (null targets) $
        putStrLn "@[daemonCmd] note: no targets configured under 'daemon.targets' in config.yaml; polling browser health only."
      withManagedBrowser browserCfg $ do
        _ <- runDaemonLoop handle browserCfg daemonCfg driverForVendor targets
        pure ()
