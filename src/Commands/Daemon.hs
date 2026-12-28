module Commands.Daemon
  ( daemonCmd
  ) where

import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), OpsConfig (..), toAccountTarget)
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Infra.Ops.Alerts (newAlertState)
import Collector.Orchestration.AccountSync (runDbDaemonLoopManaged)
import Collector.Orchestration.StatusApi (pgStatusBackend, withStatusServer)
import Data.Time (getCurrentTime)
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
      serveStatus = cliOpts.serveStatusDCO || rtOpts.opsConf.statusApiEnabledOC
  if cliOpts.fromDbDCO
    then do
      startedAt <- getCurrentTime
      alertState <- newAlertState
      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool ->
        let runLoop =
              withManagedBrowser browserCfg $
                runDbDaemonLoopManaged
                  handle
                  pool
                  browserCfg
                  mbS3Conn
                  daemonCfg
                  rtOpts.opsConf
                  (Just alertState)
                  driverForVendor
                  cliOpts.accountFilterDCO
         in if serveStatus
              then
                let backend = pgStatusBackend startedAt handle pool mbS3Conn alertState
                 in withStatusServer rtOpts.serverPort rtOpts.corsPolicy backend runLoop
              else runLoop
    else do
      when (null targets) $
        putStrLn "@[daemonCmd] note: no targets configured under 'daemon.targets' in config.yaml; polling browser health only."
      withManagedBrowser browserCfg $ do
        _ <- runDaemonLoop handle browserCfg daemonCfg driverForVendor targets
        pure ()
