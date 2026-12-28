#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd06 directory. No Git, DB or network operations.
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
  )
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))

edits :: [(FilePath, [(T.Text, T.Text)])]
edits =
  [ ( "package.yaml"
    , [ ( "version:             0.1.5.0"
      , "version:             0.1.6.0"
      )
      , ( "- ci/integrate_05.hs\n- Support/001_chat_core.sql"
      , "- ci/integrate_05.hs\n- ci/integrate_06.hs\n- Support/001_chat_core.sql\n- Support/systemd/collector-xpra.service\n- Support/systemd/collector-chromium@.service\n- Support/systemd/collector-daemon.service"
      )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.5.0 - 2026-12-27"
      , "## Unreleased\n\n## 0.1.6.0 - 2026-12-27\n- COL-WD06: Managed long-term Linux background operations (bounded exponential retry backoff, Linux /proc VmRSS watchdog & stale SingletonLock cleanup, rate-limited auth alert hooks, local Servant Status & Control HTTP API on /health /accounts/status /accounts/:sel/resume, systemd unit templates for Xpra + Chromium + collector-daemon, and live qualify-ops gate).\n\n## 0.1.5.0 - 2026-12-27"
      )
      ]
    )
  , ( "README.md"
    , [ ( "**Development increment: COL-WD05 — Anthropic Claude end-to-end incremental ingestion (0.1.5.0).**"
      , "**Development increment: COL-WD06 — Managed long-term Linux background operations (0.1.6.0).**"
      )
      , ( "See [docs/COL-WD01.md](docs/COL-WD01.md) through [docs/COL-WD05.md](docs/COL-WD05.md) for architecture and validation details."
      , "10. Qualify the Status/Control HTTP API & auth circuit-breaker resume flow and deploy Linux `systemd` units:\n   ```bash\n   stack exec -- collector -c examples/config.yaml qualify-ops --apply-schema\n   ```\n\nSee [docs/COL-WD01.md](docs/COL-WD01.md) through [docs/COL-WD06.md](docs/COL-WD06.md) and [docs/OPERATIONS.md](docs/OPERATIONS.md) for architecture and Linux operations runbook."
      )
      ]
    )
  , ( "src/Collector/Core/Config.hs"
    , [ ( "  , BrowserConfig (..)\n  , DaemonConfig (..)\n  , defaultBrowserConf\n  , defaultDaemonConf"
      , "  , BrowserConfig (..)\n  , DaemonConfig (..)\n  , OpsConfig (..)\n  , defaultBrowserConf\n  , defaultDaemonConf\n  , defaultOpsConf"
      )
      , ( "defaultBrowserConf :: FilePath -> BrowserConfig"
      , "data OpsConfig = OpsConfig\n  { statusApiEnabledOC :: Bool\n  , alertCmdOC :: Maybe FilePath\n  , alertCooldownSecOC :: Int\n  , maxRetryAttemptsOC :: Int\n  , retryBaseDelayMsOC :: Int\n  , rssLimitMbOC :: Maybe Int\n  , operatorLockFileOC :: Maybe FilePath\n  }\n  deriving stock (Eq, Show, Generic)\n  deriving anyclass (FromJSON, ToJSON)\n\ndefaultOpsConf :: OpsConfig\ndefaultOpsConf =\n  OpsConfig\n    { statusApiEnabledOC = False\n    , alertCmdOC = Nothing\n    , alertCooldownSecOC = 1800\n    , maxRetryAttemptsOC = 3\n    , retryBaseDelayMsOC = 1000\n    , rssLimitMbOC = Nothing\n    , operatorLockFileOC = Nothing\n    }\n\ndefaultBrowserConf :: FilePath -> BrowserConfig"
      )
      ]
    )
  , ( "src/Options/ConfFile.hs"
    , [ ( "data DaemonOpts = DaemonOpts {\n    pollIntervalSec :: Maybe Int\n  , jitterSec :: Maybe Int\n  , threadPacingMs :: Maybe Int\n  , maxCycles :: Maybe Int\n  , targets :: Maybe [ProbeTargetOpts]\n  }\n  deriving stock (Show, Generic)\n\ndata FileOptions = FileOptions {\n  debug :: Maybe Int\n  , primaryLocale :: Maybe String\n  , db :: Maybe PgDbOpts\n  , server :: Maybe ServerOpts\n  , jwt :: Maybe JwtOpts\n  , cors :: Maybe CorsOpts\n  , s3store :: Maybe S3Options\n  , browser :: Maybe BrowserOpts\n  , daemon :: Maybe DaemonOpts\n }"
      , "data DaemonOpts = DaemonOpts {\n    pollIntervalSec :: Maybe Int\n  , jitterSec :: Maybe Int\n  , threadPacingMs :: Maybe Int\n  , maxCycles :: Maybe Int\n  , targets :: Maybe [ProbeTargetOpts]\n  }\n  deriving stock (Show, Generic)\n\ndata OpsOpts = OpsOpts {\n    statusApiEnabled :: Maybe Bool\n  , alertCmd :: Maybe FilePath\n  , alertCooldownSec :: Maybe Int\n  , maxRetryAttempts :: Maybe Int\n  , retryBaseDelayMs :: Maybe Int\n  , rssLimitMb :: Maybe Int\n  , operatorLockFile :: Maybe FilePath\n  }\n  deriving stock (Show, Generic)\n\ndata FileOptions = FileOptions {\n  debug :: Maybe Int\n  , primaryLocale :: Maybe String\n  , db :: Maybe PgDbOpts\n  , server :: Maybe ServerOpts\n  , jwt :: Maybe JwtOpts\n  , cors :: Maybe CorsOpts\n  , s3store :: Maybe S3Options\n  , browser :: Maybe BrowserOpts\n  , daemon :: Maybe DaemonOpts\n  , ops :: Maybe OpsOpts\n }"
      )
      , ( "    , browser = Nothing\n    , daemon = Nothing\n    }"
      , "    , browser = Nothing\n    , daemon = Nothing\n    , ops = Nothing\n    }"
      )
      , ( "instance Aes.FromJSON ProbeTargetOpts\ninstance Aes.FromJSON DaemonOpts"
      , "instance Aes.FromJSON ProbeTargetOpts\ninstance Aes.FromJSON DaemonOpts\ninstance Aes.FromJSON OpsOpts"
      )
      ]
    )
  , ( "src/Options/Runtime.hs"
    , [ ( "import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), defaultBrowserConf, defaultDaemonConf)"
      , "import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), OpsConfig (..), defaultBrowserConf, defaultDaemonConf, defaultOpsConf)"
      )
      , ( "    , browserConf :: BrowserConfig\n    , daemonConf :: DaemonConfig\n  }"
      , "    , browserConf :: BrowserConfig\n    , daemonConf :: DaemonConfig\n    , opsConf :: OpsConfig\n  }"
      )
      , ( "    , browserConf = defaultBrowserConf homeDir\n    , daemonConf = defaultDaemonConf\n  }"
      , "    , browserConf = defaultBrowserConf homeDir\n    , daemonConf = defaultDaemonConf\n    , opsConf = defaultOpsConf\n  }"
      )
      ]
    )
  , ( "src/Options.hs"
    , [ ( "import qualified Collector.Core.Config as Cfg (BrowserConfig (..), DaemonConfig (..), ProbeTargetConfig (..))"
      , "import qualified Collector.Core.Config as Cfg (BrowserConfig (..), DaemonConfig (..), OpsConfig (..), ProbeTargetConfig (..))"
      )
      , ( "type DaemonOptIOSt = StateT Cfg.DaemonConfig (StateT Rt.RunOptions IO) ConfError"
      , "type DaemonOptIOSt = StateT Cfg.DaemonConfig (StateT Rt.RunOptions IO) ConfError\ntype OpsOptIOSt = StateT Cfg.OpsConfig (StateT Rt.RunOptions IO) ConfError"
      )
      , ( "    innerConf (\\nVal s -> s { Rt.daemonConf = nVal }) parseDaemon curSt.daemonConf file.daemon\n    pure $ Right ()"
      , "    innerConf (\\nVal s -> s { Rt.daemonConf = nVal }) parseDaemon curSt.daemonConf file.daemon\n    innerConf (\\nVal s -> s { Rt.opsConf = nVal }) parseOps curSt.opsConf file.ops\n    pure $ Right ()"
      )
      , ( "  toProbeTarget :: Int -> Fo.ProbeTargetOpts -> Cfg.ProbeTargetConfig"
      , "  parseOps :: Fo.OpsOpts -> OpsOptIOSt\n  parseOps oo = do\n    mconf oo.statusApiEnabled $ \\nVal s -> s { Cfg.statusApiEnabledOC = nVal }\n    _ <- resolveValue oo.alertCmd $ \\nVal s -> s { Cfg.alertCmdOC = Just nVal }\n    mconf oo.alertCooldownSec $ \\nVal s -> s { Cfg.alertCooldownSecOC = nVal }\n    mconf oo.maxRetryAttempts $ \\nVal s -> s { Cfg.maxRetryAttemptsOC = nVal }\n    mconf oo.retryBaseDelayMs $ \\nVal s -> s { Cfg.retryBaseDelayMsOC = nVal }\n    mconf oo.rssLimitMb $ \\nVal s -> s { Cfg.rssLimitMbOC = Just nVal }\n    _ <- resolveValue oo.operatorLockFile $ \\nVal s -> s { Cfg.operatorLockFileOC = Just nVal }\n    pure $ Right ()\n\n  toProbeTarget :: Int -> Fo.ProbeTargetOpts -> Cfg.ProbeTargetConfig"
      )
      ]
    )
  , ( "src/Collector/Orchestration/AccountSync.hs"
    , [ ( "import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..))"
      , "import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), OpsConfig (..), defaultOpsConf)"
      )
      , ( "import Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)"
      , "import Collector.Infra.Ops.Alerts (AlertState, notifyAuthAlert)\nimport Collector.Infra.Ops.Retry (RetryPolicy (..), defaultRetryPolicy, retryWithBackoff)\nimport Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)\nimport Control.Concurrent.STM (atomically, modifyTVar')"
      )
      , ( "runDbDaemonLoop ::\n  DaemonHandle ->\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  DaemonConfig ->\n  (VendorId -> VendorDriver) ->\n  Maybe Text ->\n  IO ()\nrunDbDaemonLoop handle pool browserCfg mbS3Conn daemonCfg resolveDriver mbSelector = do"
      , "runDbDaemonLoop ::\n  DaemonHandle ->\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  DaemonConfig ->\n  (VendorId -> VendorDriver) ->\n  Maybe Text ->\n  IO ()\nrunDbDaemonLoop handle pool browserCfg mbS3Conn daemonCfg resolveDriver mbSelector =\n  runDbDaemonLoopManaged handle pool browserCfg mbS3Conn daemonCfg defaultOpsConf Nothing resolveDriver mbSelector\n\nrunDbDaemonLoopManaged ::\n  DaemonHandle ->\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  DaemonConfig ->\n  OpsConfig ->\n  Maybe AlertState ->\n  (VendorId -> VendorDriver) ->\n  Maybe Text ->\n  IO ()\nrunDbDaemonLoopManaged handle pool browserCfg mbS3Conn daemonCfg opsCfg mbAlertState resolveDriver mbSelector = do"
      )
      , ( "          eiSummaries <-\n            syncAccountsBatch\n              handle\n              pool\n              browserCfg\n              mbS3Conn\n              daemonCfg.threadPacingMsDC\n              resolveDriver\n              mbSelector\n              onlyDue"
      , "          let retryPol =\n                defaultRetryPolicy\n                  { rpMaxAttempts = max 1 opsCfg.maxRetryAttemptsOC\n                  , rpBaseDelayMs = max 100 opsCfg.retryBaseDelayMsOC\n                  }\n              sleepRetry ms = do\n                _ <- sleepInterruptibleMs handle.shutdownVarDH ms\n                pure ()\n          eiSummaries <-\n            retryWithBackoff retryPol (const True) sleepRetry $\n              syncAccountsBatch\n                handle\n                pool\n                browserCfg\n                mbS3Conn\n                daemonCfg.threadPacingMsDC\n                resolveDriver\n                mbSelector\n                onlyDue\n          atomically (modifyTVar' handle.completedCyclesVarDH (+ 1))"
      )
      , ( "              mapM_ (putStrLn . T.unpack . (\"  \" <>) . renderAccountSyncSummary) summaries"
      , "              mapM_ (putStrLn . T.unpack . (\"  \" <>) . renderAccountSyncSummary) summaries\n              case mbAlertState of\n                Nothing -> pure ()\n                Just alertSt ->\n                  mapM_\n                    ( \\s ->\n                        case s of\n                          AccountSyncFailed acct reason\n                            | \"AUTH REQUIRED:\" `T.isPrefixOf` reason -> do\n                                _ <-\n                                  notifyAuthAlert\n                                    alertSt\n                                    opsCfg.alertCmdOC\n                                    opsCfg.alertCooldownSecOC\n                                    acct.carUid\n                                    (vendorSlug acct.carVendor)\n                                    acct.carLabel\n                                    reason\n                                pure ()\n                          _ -> pure ()\n                    )\n                    summaries"
      )
      , ( "  , runDbDaemonLoop\n  , renderAccountSyncSummary"
      , "  , runDbDaemonLoop\n  , runDbDaemonLoopManaged\n  , renderAccountSyncSummary"
      )
      ]
    )
  , ( "src/Commands/Daemon.hs"
    , [ ( "import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), toAccountTarget)\nimport Collector.Infra.Browser.Launcher (withManagedBrowser)\nimport Collector.Orchestration.AccountSync (runDbDaemonLoop)"
      , "import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), OpsConfig (..), toAccountTarget)\nimport Collector.Infra.Browser.Launcher (withManagedBrowser)\nimport Collector.Infra.Ops.Alerts (newAlertState)\nimport Collector.Orchestration.AccountSync (runDbDaemonLoopManaged)\nimport Collector.Orchestration.StatusApi (pgStatusBackend, withStatusServer)\nimport Data.Time (getCurrentTime)"
      )
      , ( "  let mbS3Conn = fmap S3Ops.makeS3Conn rtOpts.s3store\n  if cliOpts.fromDbDCO\n    then\n      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \\pool ->\n        withManagedBrowser browserCfg $\n          runDbDaemonLoop handle pool browserCfg mbS3Conn daemonCfg driverForVendor cliOpts.accountFilterDCO"
      , "  let mbS3Conn = fmap S3Ops.makeS3Conn rtOpts.s3store\n      serveStatus = cliOpts.serveStatusDCO || rtOpts.opsConf.statusApiEnabledOC\n  if cliOpts.fromDbDCO\n    then do\n      startedAt <- getCurrentTime\n      alertState <- newAlertState\n      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \\pool ->\n        let runLoop =\n              withManagedBrowser browserCfg $\n                runDbDaemonLoopManaged\n                  handle\n                  pool\n                  browserCfg\n                  mbS3Conn\n                  daemonCfg\n                  rtOpts.opsConf\n                  (Just alertState)\n                  driverForVendor\n                  cliOpts.accountFilterDCO\n         in if serveStatus\n              then\n                let backend = pgStatusBackend startedAt handle pool mbS3Conn alertState\n                 in withStatusServer rtOpts.serverPort rtOpts.corsPolicy backend runLoop\n              else runLoop"
      )
      ]
    )
  , ( "src/Commands.hs"
    , [ ( "  , module Commands.QualifyOpenAi\n  , module Commands.QualifyClaude\n )"
      , "  , module Commands.QualifyOpenAi\n  , module Commands.QualifyClaude\n  , module Commands.QualifyOps\n )"
      )
      , ( "import Commands.QualifyOpenAi\nimport Commands.QualifyClaude"
      , "import Commands.QualifyOpenAi\nimport Commands.QualifyClaude\nimport Commands.QualifyOps"
      )
      ]
    )
  , ( "src/MainLogic.hs"
    , [ ( "            Opt.QualifyOpenAiCmd qoOpts -> Cmd.qualifyOpenAiCmd qoOpts\n            Opt.QualifyClaudeCmd qclOpts -> Cmd.qualifyClaudeCmd qclOpts"
      , "            Opt.QualifyOpenAiCmd qoOpts -> Cmd.qualifyOpenAiCmd qoOpts\n            Opt.QualifyClaudeCmd qclOpts -> Cmd.qualifyClaudeCmd qclOpts\n            Opt.QualifyOpsCmd qopOpts -> Cmd.qualifyOpsCmd qopOpts"
      )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "  , fromDbDCO :: Bool\n  , accountFilterDCO :: Maybe Text\n  }"
      , "  , fromDbDCO :: Bool\n  , accountFilterDCO :: Maybe Text\n  , serveStatusDCO :: Bool\n  }"
      )
      , ( "  | QualifyOpenAiCmd QualifyOpenAiCliOpts\n  | QualifyClaudeCmd QualifyClaudeCliOpts\n  deriving stock (Show)"
      , "  | QualifyOpenAiCmd QualifyOpenAiCliOpts\n  | QualifyClaudeCmd QualifyClaudeCliOpts\n  | QualifyOpsCmd QualifyOpsCliOpts\n  deriving stock (Show)\n\ndata QualifyOpsCliOpts = QualifyOpsCliOpts {\n    sqlFileQOO :: FilePath\n  , applySchemaQOO :: Bool\n  }\n  deriving stock (Show)"
      )
      , ( "      , (\"qualify-claude\", qualifyClaudeOptsP, \"Qualify Anthropic Claude extraction, ISO watermark skipping, and branch-switch archival.\")\n      ]"
      , "      , (\"qualify-claude\", qualifyClaudeOptsP, \"Qualify Anthropic Claude extraction, ISO watermark skipping, and branch-switch archival.\")\n      , (\"qualify-ops\", qualifyOpsOptsP, \"Qualify Linux background ops: Status API (/health, /accounts/status, /resume) & auth circuit breakers.\")\n      ]"
      )
      , ( "      <*> switch (long \"from-db\" <> help \"Poll due accounts registered in PostgreSQL chat.account.\")\n      <*> optional (strOption (long \"account\" <> metavar \"SEL\" <> help \"Restrict DB polling to one account (uid, UUID, vendor:label, or label).\"))"
      , "      <*> switch (long \"from-db\" <> help \"Poll due accounts registered in PostgreSQL chat.account.\")\n      <*> optional (strOption (long \"account\" <> metavar \"SEL\" <> help \"Restrict DB polling to one account (uid, UUID, vendor:label, or label).\"))\n      <*> switch (long \"serve-status\" <> help \"Expose the local Status & Control HTTP API alongside the DB daemon loop.\")"
      )
      , ( "      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL Claude qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      , "      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL Claude qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))\n\nqualifyOpsOptsP :: Parser Command\nqualifyOpsOptsP =\n  fmap QualifyOpsCmd $\n    QualifyOpsCliOpts\n      <$> strOption (long \"sql-file\" <> value \"Support/001_chat_core.sql\" <> showDefault <> metavar \"SQLFILE\" <> help \"Path to Support/001_chat_core.sql when --apply-schema is used.\")\n      <*> switch (long \"apply-schema\" <> help \"Apply Support/001_chat_core.sql idempotently before running live ops qualification.\")"
      )
      ]
    )
  , ( "test/Wd01.hs"
    , [ ( "              , Fo.browser = Just brOpts\n              , Fo.daemon = Just dmOpts\n              }"
      , "              , Fo.browser = Just brOpts\n              , Fo.daemon = Just dmOpts\n              , Fo.ops = Nothing\n              }"
      )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "import qualified Wd05\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests\n  Wd03.tests\n  Wd04.tests\n  Wd05.tests"
      , "import qualified Wd05\nimport qualified Wd06\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests\n  Wd03.tests\n  Wd04.tests\n  Wd05.tests\n  Wd06.tests"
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

main :: IO ()
main = do
  args <- getArgs
  (repo, mode) <- case args of
    [r, m] | m `elem` ["--check", "--apply"] -> (,) <$> makeAbsolute r <*> pure m
    _ -> die "usage: runghc ci/integrate_06.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "src/Collector/Orchestration/StatusApi.hs"
  unless exists (die "Run from extracted col-wd06 directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "Support/001_chat_core.sql"
    , "src/Collector/Vendors/Anthropic/Claude/Sync.hs"
    , "src/Collector/Orchestration/AccountSync.hs"
    , "test/Wd05.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing COL-WD05 baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD06" readme) (die "COL-WD06 already applied in target README.md")
  unless (BS.isInfixOf "COL-WD05" readme) (die "Expected COL-WD05 README; verify baseline checkout")

  patched <- forM edits $ \(p, changes) -> do
    old <- BS.readFile (repo </> p)
    decoded <- either (die . show) pure (E.decodeUtf8' old)
    let normalized = T.replace "\r\n" "\n" decoded
    updated <- foldEdits p normalized changes
    pure (p, Just old, E.encodeUtf8 updated)

  paths <- concat <$> mapM walk ["Support", "src", "docs", "test", "ci"]
  copies <- forM paths $ \p -> do
    present <- doesFileExist (repo </> p)
    when present (die ("Unexpected existing file: " ++ p))
    new <- BS.readFile p
    pure (p, Nothing, new)

  let changes = patched ++ copies
  forM_ changes $ \(p, _, _) -> putStrLn p

  when (mode == "--apply") $ do
    forM_ changes $ \(p, old, _) -> do
      present <- doesFileExist (repo </> p)
      now <- if present then Just <$> BS.readFile (repo </> p) else pure Nothing
      unless (now == old) (die ("Destination changed during preflight: " ++ p))

    forM_ changes $ \(p, _, new) -> do
      createDirectoryIfMissing True (takeDirectory (repo </> p))
      BS.writeFile (repo </> p) new

  putStrLn
    ( show (length changes)
        ++ " files "
        ++ if mode == "--apply"
          then "installed; run 'stack build', 'stack test', and 'stack exec -- collector qualify-ops --apply-schema'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es
