#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd01 directory. No Git, DB or network operations.
module Main where

import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , makeAbsolute
  , removeDirectory
  , removeFile
  )
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))

obsoleteFiles :: [FilePath]
obsoleteFiles =
  [ "src/OmniSync/Core/Provider.hs"
  , "src/OmniSync/Core/Types.hs"
  , "src/OmniSync/Orchestration/SyncEngine.hs"
  ]

obsoleteDirs :: [FilePath]
obsoleteDirs =
  [ "src/OmniSync/Core"
  , "src/OmniSync/Orchestration"
  , "src/OmniSync"
  ]

edits :: [(FilePath, [(T.Text, T.Text)])]
edits =
  [ ( "package.yaml"
    , [ ("version:             0.1.0.0", "version:             0.1.0.1")
      , ( "extra-source-files:\n- README.md\n- CHANGELOG.md"
        , "extra-source-files:\n- README.md\n- CHANGELOG.md\n- ci/integrate_01.hs\n- examples/config.yaml"
        )
      , ( "  - servant-auth\n  - servant-auth-server\n  - servant-multipart"
        , "  - servant-auth\n  - servant-auth-server\n  - servant-multipart\n  # For COL-WD01 CDP daemon & tests:\n  - async\n  - base16-bytestring\n  - containers\n  - cryptohash-sha256\n  - hspec\n  - http-client\n  - http-client-tls\n  - network\n  - network-uri\n  - process\n  - stm\n  - tagsoup\n  - uuid\n  - websockets"
        )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.0.0 - YYYY-MM-DD"
        , "## Unreleased\n\n## 0.1.0.1 - 2026-12-26\n- COL-WD01: STM-backed Chromium CDP interrogation engine, bracketed ephemeral tab management, FUDD YAML browser/daemon/S3 configuration, developer polling daemon, and deterministic CDP qualification suite.\n\n## 0.1.0.0 - YYYY-MM-DD"
        )
      ]
    )
  , ( "README.md"
    , [ ( "# collector"
        , "# collector\n\n**Development increment: COL-WD01 — Chromium CDP interrogation engine and developer daemon (0.1.0.1).**\n\nContinuous AI chat conversation collector built on the FUDD application scaffold.\n\n## Quick Start (Developer Environment)\n\n1. Build and run the offline regression test suite:\n   ```bash\n   stack build\n   stack test\n   ```\n2. Qualify against a live local Chromium instance (either already listening on `--remote-debugging-port=9222` or spawned with `--auto-launch`):\n   ```bash\n   stack exec -- collector qualify-cdp --cdp-port 9222 --cycles 3 --interval 1\n   ```\n3. Run a single interrogation pass or start the periodic daemon using a FUDD YAML config (`examples/config.yaml` or `~/.fudd/collector/config.yaml`):\n   ```bash\n   stack exec -- collector sync-once --cdp-port 9222 --url https://www.google.com/ai\n   stack exec -- collector -c examples/config.yaml daemon\n   ```\n\nSee [docs/COL-WD01.md](docs/COL-WD01.md) for architecture and validation details."
        )
      ]
    )
  , ( "src/DB/Connect.hs"
    , [ ( "    poolSettings = [Pc.size dbC.poolSize, Pc.acquisitionTimeout dbC.acqTimeout, Pc.agingTimeout dbC.poolTimeOut, Pc.acquisitionTimeout dbC.poolIdleTime]"
        , "    poolSettings = [Pc.size dbC.poolSize, Pc.acquisitionTimeout dbC.acqTimeout, Pc.agingTimeout dbC.poolTimeOut, Pc.idlenessTimeout dbC.poolIdleTime]"
        )
      ]
    )
  , ( "src/Commands.hs"
    , [ ( "  , module Commands.Version\n  -- HERE: export additional commands:\n  -- Eg: , module Commands.Import"
        , "  , module Commands.Version\n  , module Commands.Daemon\n  , module Commands.SyncOnce\n  , module Commands.Qualify"
        )
      , ( "import Commands.Version\n-- HERE: import additional commands:\n-- Eg: import Commands.Import"
        , "import Commands.Version\nimport Commands.Daemon\nimport Commands.SyncOnce\nimport Commands.Qualify"
        )
      ]
    )
  , ( "src/MainLogic.hs"
    , [ ( "            Opt.HelpCmd -> Cmd.helpCmd\n            Opt.VersionCmd -> Cmd.versionCmd\n            -- HERE: add the other commands for this project."
        , "            Opt.HelpCmd -> Cmd.helpCmd\n            Opt.VersionCmd -> Cmd.versionCmd\n            Opt.DaemonCmd dOpts -> Cmd.daemonCmd dOpts\n            Opt.SyncOnceCmd sOpts -> Cmd.syncOnceCmd sOpts\n            Opt.QualifyCdpCmd qOpts -> Cmd.qualifyCdpCmd qOpts"
        )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "data Command =\n  HelpCmd\n  | VersionCmd\n  -- HERE: New command types:\n  -- Eg: | ImportCmd Text Text\n  deriving stock (Show)"
        , "data DaemonCliOpts = DaemonCliOpts {\n    cyclesDCO :: Maybe Int\n  , intervalSecDCO :: Maybe Int\n  , cdpPortDCO :: Maybe Int\n  , autoLaunchDCO :: Bool\n  }\n  deriving stock (Show)\n\ndata SyncOnceCliOpts = SyncOnceCliOpts {\n    targetUrlSCO :: Maybe Text\n  , cdpPortSCO :: Maybe Int\n  , wirePatternSCO :: Maybe Text\n  , domSelectorSCO :: Maybe Text\n  , autoLaunchSCO :: Bool\n  }\n  deriving stock (Show)\n\ndata QualifyCdpCliOpts = QualifyCdpCliOpts {\n    cdpPortQCO :: Maybe Int\n  , cyclesQCO :: Int\n  , intervalSecQCO :: Int\n  , autoLaunchQCO :: Bool\n  }\n  deriving stock (Show)\n\ndata Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  deriving stock (Show)"
        )
      , ( "      <> help \"Global config file (default is ~/.collector/config.yaml).\""
        , "      <> help \"Global config file (default is ~/.fudd/collector/config.yaml).\""
        )
      , ( "      (\"help\", pure HelpCmd, \"Help about any command.\")\n      , (\"version\", pure VersionCmd, \"Shows the version number of importer.\")\n      -- HERE: additional commands:\n      -- Eg: (\"import\", importOpts, \"Loads up a path into BeeBoD.\")\n      ]"
        , "      (\"help\", pure HelpCmd, \"Help about any command.\")\n      , (\"version\", pure VersionCmd, \"Shows the version number of importer.\")\n      , (\"daemon\", daemonOptsP, \"Run the periodic Chromium CDP interrogation daemon.\")\n      , (\"sync-once\", syncOnceOptsP, \"Execute a single Chromium CDP interrogation pass.\")\n      , (\"qualify-cdp\", qualifyCdpOptsP, \"Qualify live Chromium CDP interrogation against an embedded SPA fixture.\")\n      ]"
        )
      , ( "{- HERE: additional options parser:\nEg:\nimportOpts :: Parser Command\nimportOpts =\n  ImportCmd <$> strArgument (metavar \"TAXO\" <> help \"Taxonomy root where paths are inserted.\")\n    <*> strArgument (metavar \"PATH\" <> help \"Directory to import into Beebod.\")\n-}"
        , "daemonOptsP :: Parser Command\ndaemonOptsP =\n  fmap DaemonCmd $\n    DaemonCliOpts\n      <$> optional (option auto (long \"cycles\" <> metavar \"N\" <> help \"Stop after N poll cycles (default: continuous).\"))\n      <*> optional (option auto (long \"interval\" <> metavar \"SEC\" <> help \"Override poll interval in seconds.\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if CDP port is not listening.\")\n\nsyncOnceOptsP :: Parser Command\nsyncOnceOptsP =\n  fmap SyncOnceCmd $\n    SyncOnceCliOpts\n      <$> optional (strOption (long \"url\" <> metavar \"URL\" <> help \"Ad-hoc URL to interrogate in an ephemeral tab.\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> optional (strOption (long \"wire-pattern\" <> metavar \"PAT\" <> help \"Pipe-separated URL substrings for CDP response capture.\"))\n      <*> optional (strOption (long \"selector\" <> metavar \"CSS\" <> help \"CSS selector for post-hydration DOM extraction.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if CDP port is not listening.\")\n\nqualifyCdpOptsP :: Parser Command\nqualifyCdpOptsP =\n  fmap QualifyCdpCmd $\n    QualifyCdpCliOpts\n      <$> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> option auto (long \"cycles\" <> value 3 <> showDefault <> metavar \"N\" <> help \"Number of SPA qualification cycles.\")\n      <*> option auto (long \"interval\" <> value 1 <> showDefault <> metavar \"SEC\" <> help \"Delay in seconds between qualification cycles.\")\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if CDP port is not listening.\")"
        )
      ]
    )
  , ( "src/Options/ConfFile.hs"
    , [ ( "data CorsOpts = CorsOpts {\n    oEnabled :: Maybe Bool\n  , allowed :: Maybe [String]\n  }\n  deriving stock (Show, Generic)\n\ndata FileOptions = FileOptions {\n  debug :: Maybe Int\n  , primaryLocale :: Maybe String\n  , db :: Maybe PgDbOpts\n  , server :: Maybe ServerOpts\n  , jwt :: Maybe JwtOpts\n  , cors :: Maybe CorsOpts\n  -- HERE: add new parameters received from the config file:\n  -- Et: , rootDir :: Maybe String\n }\n deriving stock (Show, Generic)"
        , "data CorsOpts = CorsOpts {\n    oEnabled :: Maybe Bool\n  , allowed :: Maybe [String]\n  }\n  deriving stock (Show, Generic)\n\ndata S3Options = S3Options {\n    accessKey :: Maybe Text\n  , secretKey :: Maybe Text\n  , host :: Maybe Text\n  , region :: Maybe Text\n  , bucket :: Maybe Text\n  }\n  deriving stock (Show, Generic)\n\ndata BrowserOpts = BrowserOpts {\n    cdpHost :: Maybe Text\n  , cdpPort :: Maybe Int\n  , binary :: Maybe FilePath\n  , profileDir :: Maybe FilePath\n  , autoLaunch :: Maybe Bool\n  , headless :: Maybe Bool\n  , commandTimeoutMs :: Maybe Int\n  , navigationWaitMs :: Maybe Int\n  , maxNetworkBufferMb :: Maybe Int\n  }\n  deriving stock (Show, Generic)\n\ndata ProbeTargetOpts = ProbeTargetOpts {\n    id :: Maybe Text\n  , label :: Maybe Text\n  , vendor :: Maybe Text\n  , url :: Text\n  , cdpPort :: Maybe Int\n  , wirePattern :: Maybe Text\n  , domSelector :: Maybe Text\n  }\n  deriving stock (Show, Generic)\n\ndata DaemonOpts = DaemonOpts {\n    pollIntervalSec :: Maybe Int\n  , jitterSec :: Maybe Int\n  , threadPacingMs :: Maybe Int\n  , maxCycles :: Maybe Int\n  , targets :: Maybe [ProbeTargetOpts]\n  }\n  deriving stock (Show, Generic)\n\ndata FileOptions = FileOptions {\n  debug :: Maybe Int\n  , primaryLocale :: Maybe String\n  , db :: Maybe PgDbOpts\n  , server :: Maybe ServerOpts\n  , jwt :: Maybe JwtOpts\n  , cors :: Maybe CorsOpts\n  , s3store :: Maybe S3Options\n  , browser :: Maybe BrowserOpts\n  , daemon :: Maybe DaemonOpts\n }\n deriving stock (Show, Generic)"
        )
      , ( "instance Aes.FromJSON JwtOpts\ninstance Aes.FromJSON CorsOpts"
        , "instance Aes.FromJSON JwtOpts\ninstance Aes.FromJSON CorsOpts\ninstance Aes.FromJSON S3Options\ninstance Aes.FromJSON BrowserOpts\ninstance Aes.FromJSON ProbeTargetOpts\ninstance Aes.FromJSON DaemonOpts"
        )
      ]
    )
  , ( "src/Options/Runtime.hs"
    , [ ( "module Options.Runtime (defaultRun, RunOptions (..), PgDbConfig (..), defaultPgDbConf) where"
        , "module Options.Runtime (defaultRun, RunOptions (..), PgDbConfig (..), defaultPgDbConf, S3Config (..), defaultS3Conf) where"
        )
      , ( "import HttpSup.CorsPolicy (CORSConfig, defaultCorsPolicy)\nimport DB.Connect (PgDbConfig (..), defaultPgDbConf)"
        , "import HttpSup.CorsPolicy (CORSConfig, defaultCorsPolicy)\nimport DB.Connect (PgDbConfig (..), defaultPgDbConf)\nimport S3.Types (S3Config (..), defaultS3Conf)\nimport Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), defaultBrowserConf, defaultDaemonConf)"
        )
      , ( "    , pgDbConf :: PgDbConfig\n    -- HERE: Add additional vars for providing runtime parameters:\n    -- Eg: , root :: Text\n  }"
        , "    , pgDbConf :: PgDbConfig\n    , s3store :: Maybe S3Config\n    , browserConf :: BrowserConfig\n    , daemonConf :: DaemonConfig\n  }"
        )
      , ( "    , pgDbConf = defaultPgDbConf\n   -- HERE: Set default value for additional runtime parameters:  , root = \"/tmp\"\n  }"
        , "    , pgDbConf = defaultPgDbConf\n    , s3store = Nothing\n    , browserConf = defaultBrowserConf homeDir\n    , daemonConf = defaultDaemonConf\n  }"
        )
      ]
    )
  , ( "src/Options.hs"
    , [ ( "module Options  (\n  module Cl\n  , module Fo\n  , module Rt\n  , mergeOptions\n )"
        , "module Options  (\n  module Cl\n  , module Fo\n  , module Rt\n  , mergeOptions\n  , resolveEnvValue\n  , resolveValue\n )"
        )
      , ( "import Control.Monad.State ( MonadState (put), MonadIO, runStateT, State, StateT, modify, lift, liftIO )"
        , "import Control.Monad.State ( MonadState (get, put), MonadIO, runStateT, State, StateT, modify, lift, liftIO )"
        )
      , ( "import qualified Options.Cli as Cl (CliOptions (..), EnvOptions (..))\nimport qualified Options.ConfFile as Fo (FileOptions (..), PgDbOpts (..), ServerOpts (..), CorsOpts (..), JwtOpts (..))\nimport qualified Options.Runtime as Rt (RunOptions (..), defaultRun, PgDbConfig (..), defaultPgDbConf)\n\n\ntype ConfError = Either String ()\ntype RunOptSt = State Rt.RunOptions ConfError\ntype RunOptIOSt = StateT Rt.RunOptions IO ConfError\ntype PgDbOptIOSt = StateT Rt.PgDbConfig (StateT Rt.RunOptions IO) ConfError"
        , "import Data.Maybe (fromMaybe)\nimport qualified Options.Cli as Cl (CliOptions (..), EnvOptions (..))\nimport qualified Options.ConfFile as Fo\nimport qualified Options.Runtime as Rt (RunOptions (..), defaultRun, PgDbConfig (..), defaultPgDbConf)\nimport qualified S3.Types as S3t (S3Config (..), defaultS3Conf)\nimport qualified Collector.Core.Config as Cfg (BrowserConfig (..), DaemonConfig (..), ProbeTargetConfig (..))\nimport Collector.Core.Types (VendorId (..), parseVendorId)\n\n\ntype ConfError = Either String ()\ntype RunOptSt = State Rt.RunOptions ConfError\ntype RunOptIOSt = StateT Rt.RunOptions IO ConfError\ntype PgDbOptIOSt = StateT Rt.PgDbConfig (StateT Rt.RunOptions IO) ConfError\ntype S3OptIOSt = StateT S3t.S3Config (StateT Rt.RunOptions IO) ConfError\ntype BrowserOptIOSt = StateT Cfg.BrowserConfig (StateT Rt.RunOptions IO) ConfError\ntype DaemonOptIOSt = StateT Cfg.DaemonConfig (StateT Rt.RunOptions IO) ConfError"
        )
      , ( "    for_ file.cors parseCors\n    innerConf (\\nVal s -> s { Rt.pgDbConf = nVal }) parsePgDb Rt.defaultPgDbConf file.db\n    pure $ Right ()"
        , "    for_ file.cors parseCors\n    innerConf (\\nVal s -> s { Rt.pgDbConf = nVal }) parsePgDb Rt.defaultPgDbConf file.db\n    innerConf (\\nVal s -> s { Rt.s3store = Just nVal }) parseS3 S3t.defaultS3Conf file.s3store\n    curSt <- get\n    innerConf (\\nVal s -> s { Rt.browserConf = nVal }) parseBrowser curSt.browserConf file.browser\n    innerConf (\\nVal s -> s { Rt.daemonConf = nVal }) parseDaemon curSt.daemonConf file.daemon\n    pure $ Right ()"
        )
      , ( "-- | resolveEnvValue resolves an environment variable value.\nresolveEnvValue :: FilePath -> IO (Maybe FilePath)\nresolveEnvValue aVal =\n  case aVal of\n      '$' : aTail ->\n        let\n          (envName, leftOver) = break ('/' ==) aVal\n        in do\n        mbEnvValue <- Senv.getEnv $ aTail\n        case mbEnvValue of\n          Nothing -> pure Nothing\n          Just aVal -> pure . Just $ aVal <> leftOver\n      _ -> pure $ Just aVal"
        , "  parseS3 :: Fo.S3Options -> S3OptIOSt\n  parseS3 s3O = do\n    mconf s3O.accessKey $ \\nVal s -> s { S3t.user = nVal }\n    mconf s3O.secretKey $ \\nVal s -> s { S3t.passwd = nVal }\n    mconf s3O.host $ \\nVal s -> s { S3t.host = nVal }\n    mconf s3O.region $ \\nVal s -> s { S3t.region = nVal }\n    mconf s3O.bucket $ \\nVal s -> s { S3t.bucket = nVal }\n    pure $ Right ()\n\n  parseBrowser :: Fo.BrowserOpts -> BrowserOptIOSt\n  parseBrowser bo = do\n    mconf bo.cdpHost $ \\nVal s -> s { Cfg.cdpHostBC = nVal }\n    mconf bo.cdpPort $ \\nVal s -> s { Cfg.cdpPortBC = nVal }\n    _ <- resolveValue bo.binary $ \\nVal s -> s { Cfg.binaryBC = nVal }\n    _ <- resolveValue bo.profileDir $ \\nVal s -> s { Cfg.profileDirBC = nVal }\n    mconf bo.autoLaunch $ \\nVal s -> s { Cfg.autoLaunchBC = nVal }\n    mconf bo.headless $ \\nVal s -> s { Cfg.headlessBC = nVal }\n    mconf bo.commandTimeoutMs $ \\nVal s -> s { Cfg.commandTimeoutMsBC = nVal }\n    mconf bo.navigationWaitMs $ \\nVal s -> s { Cfg.navigationWaitMsBC = nVal }\n    mconf bo.maxNetworkBufferMb $ \\nVal s -> s { Cfg.maxNetworkBufferMbBC = nVal }\n    pure $ Right ()\n\n  parseDaemon :: Fo.DaemonOpts -> DaemonOptIOSt\n  parseDaemon dmo = do\n    mconf dmo.pollIntervalSec $ \\nVal s -> s { Cfg.pollIntervalSecDC = nVal }\n    mconf dmo.jitterSec $ \\nVal s -> s { Cfg.jitterSecDC = nVal }\n    mconf dmo.threadPacingMs $ \\nVal s -> s { Cfg.threadPacingMsDC = nVal }\n    mconf dmo.maxCycles $ \\nVal s -> s { Cfg.maxCyclesDC = Just nVal }\n    mconf dmo.targets $ \\rawTargets s ->\n      s { Cfg.targetsDC = zipWith toProbeTarget [1 :: Int ..] rawTargets }\n    pure $ Right ()\n\n  toProbeTarget :: Int -> Fo.ProbeTargetOpts -> Cfg.ProbeTargetConfig\n  toProbeTarget idx pto =\n    let defId = \"target-\" <> T.pack (show idx)\n        tid = fromMaybe defId pto.id\n        vend = fromMaybe ProbeVendor (pto.vendor >>= parseVendorId)\n     in Cfg.ProbeTargetConfig\n          { Cfg.ptcId = tid\n          , Cfg.ptcLabel = fromMaybe tid pto.label\n          , Cfg.ptcVendor = vend\n          , Cfg.ptcUrl = pto.url\n          , Cfg.ptcCdpPort = pto.cdpPort\n          , Cfg.ptcWirePattern = pto.wirePattern\n          , Cfg.ptcDomSelector = fromMaybe \"main, #rcnt, body\" pto.domSelector\n          }\n\n\n-- | resolveEnvValue resolves an environment variable value ($VAR or $VAR/sub/path).\nresolveEnvValue :: FilePath -> IO (Maybe FilePath)\nresolveEnvValue aVal =\n  case aVal of\n      '$' : aTail ->\n        let\n          (envName, leftOver) = break ('/' ==) aTail\n        in do\n        mbEnvValue <- Senv.getEnv envName\n        case mbEnvValue of\n          Nothing -> pure Nothing\n          Just envVal -> pure . Just $ envVal <> leftOver\n      _ -> pure $ Just aVal\n\nresolveValue :: (MonadIO f, MonadState s f) => Maybe String -> (String -> s -> s) -> f ConfError\nresolveValue mbVal setter =\n  case mbVal of\n    Nothing -> pure $ Right ()\n    Just rawVal -> do\n      mbRezVal <- liftIO $ resolveEnvValue rawVal\n      case mbRezVal of\n        Nothing -> pure . Left $ \"Could not resolve value: \" <> rawVal\n        Just resolved -> do\n          modify $ setter resolved\n          pure $ Right ()"
        )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "main :: IO ()\nmain = putStrLn \"Test suite not yet implemented\""
        , "import Test.Hspec (hspec)\nimport qualified Wd01\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests"
        )
      ]
    )
  ]

applyEdit :: FilePath -> T.Text -> (T.Text, T.Text) -> IO T.Text
applyEdit path body (old, new)
  | T.count old body /= 1 =
      die ("Missing or ambiguous baseline anchor in " ++ path ++ ": " ++ T.unpack old)
  | otherwise = pure (T.replace old new body)

walk :: FilePath -> IO [FilePath]
walk root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      names <- sort <$> listDirectory root
      fmap concat $ forM names $ \n -> do
        let p = root </> n
        directory <- doesDirectoryExist p
        if directory then walk p else pure [p]

removeDirIfEmpty :: FilePath -> IO ()
removeDirIfEmpty dirPath = do
  exists <- doesDirectoryExist dirPath
  when exists $ do
    entries <- listDirectory dirPath
    when (null entries) (removeDirectory dirPath)

main :: IO ()
main = do
  args <- getArgs
  (repo, mode) <- case args of
    [r, m] | m `elem` ["--check", "--apply"] -> (,) <$> makeAbsolute r <*> pure m
    _ -> die "usage: runghc ci/integrate_01.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "src/Collector/Infra/Browser/CdpClient.hs"
  unless exists (die "Run from extracted col-wd01 directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "src/MainLogic.hs"
    , "src/Options.hs"
    , "src/Options/Cli.hs"
    , "src/Options/ConfFile.hs"
    , "src/Options/Runtime.hs"
    , "src/DB/Connect.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing collector 0.1.0.0 baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD01" readme) (die "COL-WD01 already applied in target README.md")

  patched <- forM edits $ \(p, changes) -> do
    old <- BS.readFile (repo </> p)
    decoded <- either (die . show) pure (E.decodeUtf8' old)
    let normalized = T.replace "\r\n" "\n" decoded
    updated <- foldEdits p normalized changes
    pure (p, Just old, E.encodeUtf8 updated)

  paths <- concat <$> mapM walk ["src", "examples", "docs", "test", "ci"]
  copies <- forM paths $ \p -> do
    present <- doesFileExist (repo </> p)
    when present (die ("Unexpected existing file: " ++ p))
    new <- BS.readFile p
    pure (p, Nothing, new)

  toRemove <- fmap concat $ forM obsoleteFiles $ \p -> do
    present <- doesFileExist (repo </> p)
    if present
      then do
        old <- BS.readFile (repo </> p)
        pure [(p, old)]
      else pure []

  let changes = patched ++ copies
  forM_ changes $ \(p, _, _) -> putStrLn p
  forM_ toRemove $ \(p, _) -> putStrLn ("(remove) " ++ p)

  when (mode == "--apply") $ do
    forM_ changes $ \(p, old, _) -> do
      present <- doesFileExist (repo </> p)
      now <- if present then Just <$> BS.readFile (repo </> p) else pure Nothing
      unless (now == old) (die ("Destination changed during preflight: " ++ p))
    forM_ toRemove $ \(p, old) -> do
      present <- doesFileExist (repo </> p)
      unless present (die ("Obsolete file disappeared during preflight: " ++ p))
      now <- BS.readFile (repo </> p)
      unless (now == old) (die ("Obsolete file changed during preflight: " ++ p))

    forM_ toRemove $ \(p, _) -> removeFile (repo </> p)
    forM_ obsoleteDirs $ \d -> removeDirIfEmpty (repo </> d)

    forM_ changes $ \(p, _, new) -> do
      createDirectoryIfMissing True (takeDirectory (repo </> p))
      BS.writeFile (repo </> p) new

  let totalOps = length changes + length toRemove
  putStrLn
    ( show totalOps
        ++ " file operations "
        ++ if mode == "--apply"
          then "applied; run 'stack build' (regenerates collector.cabal via hpack) and 'stack test'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es
