module Options  (
  module Cl
  , module Fo
  , module Rt
  , mergeOptions
  , resolveEnvValue
  , resolveValue
 )
where

import Control.Monad.State ( MonadState (get, put), MonadIO, runStateT, State, StateT, modify, lift, liftIO )
import Control.Monad.Except ( ExceptT, MonadError (throwError) )
import Data.Functor.Identity ( Identity (..) )

import Data.Foldable (for_)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

import qualified System.IO.Error as Serr
import qualified Control.Exception as Cexc
import qualified System.Posix.Env as Senv
import qualified System.Directory as Sdir

import qualified HttpSup.CorsPolicy as Hcrs

import Data.Maybe (fromMaybe)
import qualified Options.Cli as Cl (CliOptions (..), EnvOptions (..))
import qualified Options.ConfFile as Fo
import qualified Options.Runtime as Rt (RunOptions (..), defaultRun, PgDbConfig (..), defaultPgDbConf)
import qualified S3.Types as S3t (S3Config (..), defaultS3Conf)
import qualified Collector.Core.Config as Cfg (BrowserConfig (..), DaemonConfig (..), OpsConfig (..), ProbeTargetConfig (..))
import Collector.Core.Types (VendorId (..), parseVendorId)


type ConfError = Either String ()
type RunOptSt = State Rt.RunOptions ConfError
type RunOptIOSt = StateT Rt.RunOptions IO ConfError
type PgDbOptIOSt = StateT Rt.PgDbConfig (StateT Rt.RunOptions IO) ConfError
type S3OptIOSt = StateT S3t.S3Config (StateT Rt.RunOptions IO) ConfError
type BrowserOptIOSt = StateT Cfg.BrowserConfig (StateT Rt.RunOptions IO) ConfError
type DaemonOptIOSt = StateT Cfg.DaemonConfig (StateT Rt.RunOptions IO) ConfError
type OpsOptIOSt = StateT Cfg.OpsConfig (StateT Rt.RunOptions IO) ConfError


mconf :: MonadState s m => Maybe t -> (t -> s -> s) -> m ()
mconf mbOpt setter =
  case mbOpt of
    Nothing -> pure ()
    Just opt -> modify $ setter opt

innerConf :: MonadState s f => (t1 -> s -> s) -> (t2 -> StateT t1 f (Either a b)) -> t1 -> Maybe t2 -> f ()
innerConf updState innerParser defaultVal mbOpt =
  case mbOpt of
    Nothing -> pure ()
    Just anOpt -> do
      (result, updConf) <- runStateT (innerParser anOpt) defaultVal
      case result of
        Left errMsg -> pure ()
        Right _ -> modify $ updState updConf


mergeOptions :: Cl.CliOptions -> Fo.FileOptions -> Cl.EnvOptions -> IO Rt.RunOptions
mergeOptions cli file env = do
  appHome <- case env.appHome of
    Nothing -> do
      eiHomeDir <- Cexc.try Sdir.getHomeDirectory :: IO (Either Serr.IOError FilePath)
      case eiHomeDir of
        Left err -> pure ".fudd/collector"
        Right aVal -> pure $ aVal <> "/.fudd/collector"
    Just aVal -> pure aVal
  (result, runtimeOpts) <- runStateT (parseOptions cli file) (Rt.defaultRun appHome "http://localhost" 8885)
  case result of
    Left errMsg -> error errMsg
    Right _ -> pure runtimeOpts
  where
  parseOptions :: Cl.CliOptions -> Fo.FileOptions -> RunOptIOSt
  parseOptions cli file = do
    mconf cli.debug $ \nVal s -> s { Rt.debug = nVal }
    for_ file.server parseServer
    for_ file.jwt parseJWT
    for_ file.cors parseCors
    innerConf (\nVal s -> s { Rt.pgDbConf = nVal }) parsePgDb Rt.defaultPgDbConf file.db
    innerConf (\nVal s -> s { Rt.s3store = Just nVal }) parseS3 S3t.defaultS3Conf file.s3store
    curSt <- get
    innerConf (\nVal s -> s { Rt.browserConf = nVal }) parseBrowser curSt.browserConf file.browser
    innerConf (\nVal s -> s { Rt.daemonConf = nVal }) parseDaemon curSt.daemonConf file.daemon
    innerConf (\nVal s -> s { Rt.opsConf = nVal }) parseOps curSt.opsConf file.ops
    pure $ Right ()

  parsePgDb :: Fo.PgDbOpts -> PgDbOptIOSt
  parsePgDb dbO = do
    mconf dbO.host $ \nVal s -> s { Rt.host = T.encodeUtf8 . T.pack $ nVal }
    mconf dbO.port $ \nVal s -> s { Rt.port = fromIntegral nVal }
    mconf dbO.user $ \nVal s -> s { Rt.user = T.encodeUtf8 . T.pack $ nVal }
    mconf dbO.passwd $ \nVal s -> s { Rt.passwd = T.encodeUtf8 . T.pack $ nVal }
    mconf dbO.dbase $ \nVal s -> s { Rt.dbase = T.encodeUtf8 . T.pack $ nVal }
    pure $ Right ()


  parseServer :: Fo.ServerOpts -> RunOptIOSt
  parseServer so = do
    mconf so.port $ \nVal s -> s { Rt.serverPort = nVal }
    mconf so.host $ \nVal s -> s { Rt.serverHost = nVal }
    pure $ Right ()

  parseJWT :: Fo.JwtOpts -> RunOptIOSt
  parseJWT jo = do
    case jo.jEnabled of
      Just False -> do
        modify $ \s -> s { Rt.jwkConfFile = Nothing }
        pure $ Right ()
      _ ->
        case jo.keyFile of
          Nothing -> pure $ Right ()
          Just aPath -> do
            mbJwkPath <- liftIO $ resolveEnvValue aPath
            case mbJwkPath of
              Nothing ->
                pure . Left $ "Could not resolve JWK file path: " <> aPath
              Just aPath -> do
                modify $ \s -> s { Rt.jwkConfFile = Just aPath }
                pure $ Right ()


  parseCors :: Fo.CorsOpts -> RunOptIOSt
  parseCors co = do
    case co.oEnabled of
      Just False ->
        modify $ \s -> s { Rt.corsPolicy = Nothing }
      _ ->
        mconf co.allowed $ \nVal s -> s { Rt.corsPolicy = Just $ Hcrs.defaultCorsPolicy { Hcrs.allowedOrigins = map T.pack nVal } }
    pure $ Right ()


  parseS3 :: Fo.S3Options -> S3OptIOSt
  parseS3 s3O = do
    mconf s3O.accessKey $ \nVal s -> s { S3t.user = nVal }
    mconf s3O.secretKey $ \nVal s -> s { S3t.passwd = nVal }
    mconf s3O.host $ \nVal s -> s { S3t.host = nVal }
    mconf s3O.region $ \nVal s -> s { S3t.region = nVal }
    mconf s3O.bucket $ \nVal s -> s { S3t.bucket = nVal }
    pure $ Right ()

  parseBrowser :: Fo.BrowserOpts -> BrowserOptIOSt
  parseBrowser bo = do
    mconf bo.cdpHost $ \nVal s -> s { Cfg.cdpHostBC = nVal }
    mconf bo.cdpPort $ \nVal s -> s { Cfg.cdpPortBC = nVal }
    _ <- resolveValue bo.binary $ \nVal s -> s { Cfg.binaryBC = nVal }
    _ <- resolveValue bo.profileDir $ \nVal s -> s { Cfg.profileDirBC = nVal }
    mconf bo.autoLaunch $ \nVal s -> s { Cfg.autoLaunchBC = nVal }
    mconf bo.headless $ \nVal s -> s { Cfg.headlessBC = nVal }
    mconf bo.commandTimeoutMs $ \nVal s -> s { Cfg.commandTimeoutMsBC = nVal }
    mconf bo.navigationWaitMs $ \nVal s -> s { Cfg.navigationWaitMsBC = nVal }
    mconf bo.maxNetworkBufferMb $ \nVal s -> s { Cfg.maxNetworkBufferMbBC = nVal }
    mconf bo.rewriteWsEndpoint $ \nVal s -> s { Cfg.rewriteWsEndpointBC = Just nVal }
    mconf bo.fixtureBindHost $ \nVal s -> s { Cfg.fixtureBindHostBC = Just nVal }
    mconf bo.fixtureHost $ \nVal s -> s { Cfg.fixtureHostBC = Just nVal }
    mconf bo.fixturePort $ \nVal s -> s { Cfg.fixturePortBC = Just nVal }
    pure $ Right ()

  parseDaemon :: Fo.DaemonOpts -> DaemonOptIOSt
  parseDaemon dmo = do
    mconf dmo.pollIntervalSec $ \nVal s -> s { Cfg.pollIntervalSecDC = nVal }
    mconf dmo.jitterSec $ \nVal s -> s { Cfg.jitterSecDC = nVal }
    mconf dmo.threadPacingMs $ \nVal s -> s { Cfg.threadPacingMsDC = nVal }
    mconf dmo.maxCycles $ \nVal s -> s { Cfg.maxCyclesDC = Just nVal }
    mconf dmo.targets $ \rawTargets s ->
      s { Cfg.targetsDC = zipWith toProbeTarget [1 :: Int ..] rawTargets }
    pure $ Right ()

  parseOps :: Fo.OpsOpts -> OpsOptIOSt
  parseOps oo = do
    mconf oo.statusApiEnabled $ \nVal s -> s { Cfg.statusApiEnabledOC = nVal }
    _ <- resolveValue oo.alertCmd $ \nVal s -> s { Cfg.alertCmdOC = Just nVal }
    mconf oo.alertCooldownSec $ \nVal s -> s { Cfg.alertCooldownSecOC = nVal }
    mconf oo.maxRetryAttempts $ \nVal s -> s { Cfg.maxRetryAttemptsOC = nVal }
    mconf oo.retryBaseDelayMs $ \nVal s -> s { Cfg.retryBaseDelayMsOC = nVal }
    mconf oo.rssLimitMb $ \nVal s -> s { Cfg.rssLimitMbOC = Just nVal }
    _ <- resolveValue oo.operatorLockFile $ \nVal s -> s { Cfg.operatorLockFileOC = Just nVal }
    pure $ Right ()

  toProbeTarget :: Int -> Fo.ProbeTargetOpts -> Cfg.ProbeTargetConfig
  toProbeTarget idx pto =
    let defId = "target-" <> T.pack (show idx)
        tid = fromMaybe defId pto.id
        vend = fromMaybe ProbeVendor (pto.vendor >>= parseVendorId)
     in Cfg.ProbeTargetConfig
          { Cfg.ptcId = tid
          , Cfg.ptcLabel = fromMaybe tid pto.label
          , Cfg.ptcVendor = vend
          , Cfg.ptcUrl = pto.url
          , Cfg.ptcCdpHost = pto.cdpHost
          , Cfg.ptcCdpPort = pto.cdpPort
          , Cfg.ptcWirePattern = pto.wirePattern
          , Cfg.ptcDomSelector = fromMaybe "main, #rcnt, body" pto.domSelector
          }


-- | resolveEnvValue resolves an environment variable value ($VAR or $VAR/sub/path).
resolveEnvValue :: FilePath -> IO (Maybe FilePath)
resolveEnvValue aVal =
  case aVal of
      '$' : aTail ->
        let
          (envName, leftOver) = break ('/' ==) aTail
        in do
        mbEnvValue <- Senv.getEnv envName
        case mbEnvValue of
          Nothing -> pure Nothing
          Just envVal -> pure . Just $ envVal <> leftOver
      _ -> pure $ Just aVal

resolveValue :: (MonadIO f, MonadState s f) => Maybe String -> (String -> s -> s) -> f ConfError
resolveValue mbVal setter =
  case mbVal of
    Nothing -> pure $ Right ()
    Just rawVal -> do
      mbRezVal <- liftIO $ resolveEnvValue rawVal
      case mbRezVal of
        Nothing -> pure . Left $ "Could not resolve value: " <> rawVal
        Just resolved -> do
          modify $ setter resolved
          pure $ Right ()

