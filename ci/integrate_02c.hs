#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd02c directory. No Git, DB or network operations.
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
    , [ ("version:             0.1.2.2", "version:             0.1.2.3")
      , ( "- ci/integrate_02b.hs\n- Support/001_chat_core.sql"
        , "- ci/integrate_02b.hs\n- ci/integrate_02c.hs\n- Support/001_chat_core.sql"
        )
      , ( "  - hasql\n  - hasql-th\n  - hasql-pool"
        , "  - hasql\n  - hasql-th\n  - hasql-pool\n  - hasql-transaction"
        )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.2.2 - 2026-12-26"
        , "## Unreleased\n\n## 0.1.2.3 - 2026-12-26\n- COL-WD02-C: Typed Hasql/hasql-transaction repositories for chat.account, chat.raw_object, chat.sync_run, and unified non-alternating conversation/message sequences with prefix-preserving incremental delta archival, account management CLI, DB-driven daemon scheduling, and live PostgreSQL transactional qualification (qualify-db).\n\n## 0.1.2.2 - 2026-12-26"
        )
      ]
    )
  , ( "README.md"
    , [ ( "**Development increment: COL-WD02-B — Unified multi-vendor chat SQL schema definition (0.1.2.2).**"
        , "**Development increment: COL-WD02-C — PostgreSQL repositories, sequence delta engine & account-driven scheduling (0.1.2.3).**"
        )
      , ( "See [docs/COL-WD01.md](docs/COL-WD01.md), [docs/COL-WD02A.md](docs/COL-WD02A.md), and [docs/COL-WD02B.md](docs/COL-WD02B.md) for architecture and validation details."
        , "5. Qualify transactional PostgreSQL repositories and manage registered chat accounts:\n   ```bash\n   stack exec -- collector -c examples/config.yaml qualify-db --apply-schema\n   stack exec -- collector -c examples/config.yaml account list\n   stack exec -- collector -c examples/config.yaml daemon --from-db\n   ```\n\nSee [docs/COL-WD01.md](docs/COL-WD01.md), [docs/COL-WD02A.md](docs/COL-WD02A.md), [docs/COL-WD02B.md](docs/COL-WD02B.md), and [docs/COL-WD02C.md](docs/COL-WD02C.md) for architecture and validation details."
        )
      ]
    )
  , ( "src/Commands.hs"
    , [ ( "  , module Commands.Qualify\n  , module Commands.QualifySchema\n )"
        , "  , module Commands.Qualify\n  , module Commands.QualifySchema\n  , module Commands.Account\n  , module Commands.QualifyDb\n )"
        )
      , ( "import Commands.Qualify\nimport Commands.QualifySchema"
        , "import Commands.Qualify\nimport Commands.QualifySchema\nimport Commands.Account\nimport Commands.QualifyDb"
        )
      ]
    )
  , ( "src/MainLogic.hs"
    , [ ( "            Opt.QualifyCdpCmd qOpts -> Cmd.qualifyCdpCmd qOpts\n            Opt.QualifySchemaCmd qsOpts -> Cmd.qualifySchemaCmd qsOpts"
        , "            Opt.QualifyCdpCmd qOpts -> Cmd.qualifyCdpCmd qOpts\n            Opt.QualifySchemaCmd qsOpts -> Cmd.qualifySchemaCmd qsOpts\n            Opt.AccountCmd aOpts -> Cmd.accountCmd aOpts\n            Opt.QualifyDbCmd qdOpts -> Cmd.qualifyDbCmd qdOpts"
        )
      ]
    )
  , ( "src/Commands/Daemon.hs"
    , [ ( "import Collector.Orchestration.DaemonLoop\n  ( installSignalHandlers\n  , newDaemonHandle\n  , runDaemonLoop\n  )\nimport Collector.Vendors.Probe.Driver (driverForVendor)\nimport Control.Monad (when)\nimport Options.Cli (DaemonCliOpts (..))\nimport qualified Options.Runtime as Rto"
        , "import Collector.Orchestration.AccountSync (runDbDaemonLoop)\nimport Collector.Orchestration.DaemonLoop\n  ( installSignalHandlers\n  , newDaemonHandle\n  , runDaemonLoop\n  )\nimport Collector.Vendors.Probe.Driver (driverForVendor)\nimport Control.Monad (when)\nimport qualified Control.Monad.Cont as Mc\nimport qualified DB.Connect as Dbc\nimport Options.Cli (DaemonCliOpts (..))\nimport qualified Options.Runtime as Rto"
        )
      , ( "  when (null targets) $\n    putStrLn \"@[daemonCmd] note: no targets configured under 'daemon.targets' in config.yaml; polling browser health only.\"\n\n  handle <- newDaemonHandle\n  installSignalHandlers handle\n  withManagedBrowser browserCfg $ do\n    _ <- runDaemonLoop handle browserCfg daemonCfg driverForVendor targets\n    pure ()"
        , "  handle <- newDaemonHandle\n  installSignalHandlers handle\n  if cliOpts.fromDbDCO\n    then\n      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \\pool ->\n        withManagedBrowser browserCfg $\n          runDbDaemonLoop handle pool browserCfg daemonCfg driverForVendor cliOpts.accountFilterDCO\n    else do\n      when (null targets) $\n        putStrLn \"@[daemonCmd] note: no targets configured under 'daemon.targets' in config.yaml; polling browser health only.\"\n      withManagedBrowser browserCfg $ do\n        _ <- runDaemonLoop handle browserCfg daemonCfg driverForVendor targets\n        pure ()"
        )
      ]
    )
  , ( "src/Commands/SyncOnce.hs"
    , [ ( "import Collector.Orchestration.DaemonLoop\n  ( newDaemonHandle\n  , renderCycleSummary\n  , runSingleCycle\n  )\nimport Collector.Vendors.Probe.Driver (driverForVendor)\nimport Data.Maybe (fromMaybe)\nimport qualified Data.Text as T\nimport Options.Cli (SyncOnceCliOpts (..))\nimport qualified Options.Runtime as Rto\nimport System.Exit (exitFailure)"
        , "import Collector.Orchestration.AccountSync\n  ( AccountSyncSummary (..)\n  , renderAccountSyncSummary\n  , syncAccountsBatch\n  )\nimport Collector.Orchestration.DaemonLoop\n  ( newDaemonHandle\n  , renderCycleSummary\n  , runSingleCycle\n  )\nimport Collector.Vendors.Probe.Driver (driverForVendor)\nimport Control.Monad (when)\nimport qualified Control.Monad.Cont as Mc\nimport qualified DB.Connect as Dbc\nimport Data.Maybe (fromMaybe)\nimport qualified Data.Text as T\nimport Options.Cli (SyncOnceCliOpts (..))\nimport qualified Options.Runtime as Rto\nimport System.Exit (exitFailure)"
        )
      , ( "  if null targets\n    then do\n      putStrLn \"@[syncOnceCmd] no target specified. Pass --url <URL> or configure daemon.targets in config.yaml.\"\n      exitFailure"
        , "  if cliOpts.fromDbSCO\n    then do\n      handle <- newDaemonHandle\n      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \\pool ->\n        withManagedBrowser browserCfg $ do\n          eiSummaries <-\n            syncAccountsBatch\n              handle\n              pool\n              browserCfg\n              rtOpts.daemonConf.threadPacingMsDC\n              driverForVendor\n              cliOpts.accountFilterSCO\n              False\n          case eiSummaries of\n            Left err -> do\n              putStrLn $ \"@[syncOnceCmd/DB] failed: \" <> T.unpack err\n              exitFailure\n            Right [] ->\n              putStrLn \"@[syncOnceCmd/DB] 0 enabled accounts matched.\"\n            Right summaries -> do\n              mapM_ (putStrLn . T.unpack . renderAccountSyncSummary) summaries\n              let anyFailed = any (\\s -> case s of AccountSyncFailed _ _ -> True; AccountSyncOk _ _ -> False) summaries\n              when anyFailed exitFailure\n    else if null targets\n    then do\n      putStrLn \"@[syncOnceCmd] no target specified. Pass --url <URL>, --from-db, or configure daemon.targets in config.yaml.\"\n      exitFailure"
        )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "data DaemonCliOpts = DaemonCliOpts {\n    cyclesDCO :: Maybe Int\n  , intervalSecDCO :: Maybe Int\n  , cdpHostDCO :: Maybe Text\n  , cdpPortDCO :: Maybe Int\n  , autoLaunchDCO :: Bool\n  }\n  deriving stock (Show)\n\ndata SyncOnceCliOpts = SyncOnceCliOpts {\n    targetUrlSCO :: Maybe Text\n  , cdpHostSCO :: Maybe Text\n  , cdpPortSCO :: Maybe Int\n  , wirePatternSCO :: Maybe Text\n  , domSelectorSCO :: Maybe Text\n  , autoLaunchSCO :: Bool\n  }\n  deriving stock (Show)"
        , "data DaemonCliOpts = DaemonCliOpts {\n    cyclesDCO :: Maybe Int\n  , intervalSecDCO :: Maybe Int\n  , cdpHostDCO :: Maybe Text\n  , cdpPortDCO :: Maybe Int\n  , autoLaunchDCO :: Bool\n  , fromDbDCO :: Bool\n  , accountFilterDCO :: Maybe Text\n  }\n  deriving stock (Show)\n\ndata SyncOnceCliOpts = SyncOnceCliOpts {\n    targetUrlSCO :: Maybe Text\n  , cdpHostSCO :: Maybe Text\n  , cdpPortSCO :: Maybe Int\n  , wirePatternSCO :: Maybe Text\n  , domSelectorSCO :: Maybe Text\n  , autoLaunchSCO :: Bool\n  , fromDbSCO :: Bool\n  , accountFilterSCO :: Maybe Text\n  }\n  deriving stock (Show)"
        )
      , ( "data Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  | QualifySchemaCmd QualifySchemaCliOpts\n  deriving stock (Show)"
        , "data AccountAddCliOpts = AccountAddCliOpts {\n    vendorAAO :: Text\n  , labelAAO :: Text\n  , locatorAAO :: Text\n  , entryUrlAAO :: Text\n  , wirePatternAAO :: Maybe Text\n  , domSelectorAAO :: Maybe Text\n  , intervalSecAAO :: Int\n  , topKRecentAAO :: Int\n  , disabledAAO :: Bool\n  }\n  deriving stock (Show)\n\ndata AccountSubCmd\n  = AccountAddSC AccountAddCliOpts\n  | AccountListSC Bool\n  | AccountEnableSC Text\n  | AccountDisableSC Text\n  | AccountSetLocatorSC Text Text\n  | AccountResetAuthSC Text\n  deriving stock (Show)\n\ndata QualifyDbCliOpts = QualifyDbCliOpts {\n    sqlFileQDO :: FilePath\n  , applySchemaQDO :: Bool\n  }\n  deriving stock (Show)\n\ndata Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  | QualifySchemaCmd QualifySchemaCliOpts\n  | AccountCmd AccountSubCmd\n  | QualifyDbCmd QualifyDbCliOpts\n  deriving stock (Show)"
        )
      , ( "      , (\"qualify-schema\", qualifySchemaOptsP, \"Verify Support/001_chat_core.sql and live PostgreSQL chat.* catalog.\")\n      ]"
        , "      , (\"qualify-schema\", qualifySchemaOptsP, \"Verify Support/001_chat_core.sql and live PostgreSQL chat.* catalog.\")\n      , (\"account\", accountOptsP, \"Manage registered vendor chat accounts in PostgreSQL (chat.account).\")\n      , (\"qualify-db\", qualifyDbOptsP, \"Qualify live PostgreSQL repositories and non-alternating sequence delta storage.\")\n      ]"
        )
      , ( "daemonOptsP :: Parser Command\ndaemonOptsP =\n  fmap DaemonCmd $\n    DaemonCliOpts\n      <$> optional (option auto (long \"cycles\" <> metavar \"N\" <> help \"Stop after N poll cycles (default: continuous).\"))\n      <*> optional (option auto (long \"interval\" <> metavar \"SEC\" <> help \"Override poll interval in seconds.\"))\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n\nsyncOnceOptsP :: Parser Command\nsyncOnceOptsP =\n  fmap SyncOnceCmd $\n    SyncOnceCliOpts\n      <$> optional (strOption (long \"url\" <> metavar \"URL\" <> help \"Ad-hoc URL to interrogate in an ephemeral tab.\"))\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> optional (strOption (long \"wire-pattern\" <> metavar \"PAT\" <> help \"Pipe-separated URL substrings for CDP response capture.\"))\n      <*> optional (strOption (long \"selector\" <> metavar \"CSS\" <> help \"CSS selector for post-hydration DOM extraction.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")"
        , "daemonOptsP :: Parser Command\ndaemonOptsP =\n  fmap DaemonCmd $\n    DaemonCliOpts\n      <$> optional (option auto (long \"cycles\" <> metavar \"N\" <> help \"Stop after N poll cycles (default: continuous).\"))\n      <*> optional (option auto (long \"interval\" <> metavar \"SEC\" <> help \"Override poll interval in seconds.\"))\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> switch (long \"from-db\" <> help \"Poll due accounts registered in PostgreSQL chat.account.\")\n      <*> optional (strOption (long \"account\" <> metavar \"SEL\" <> help \"Restrict DB polling to one account (uid, UUID, vendor:label, or label).\"))\n\nsyncOnceOptsP :: Parser Command\nsyncOnceOptsP =\n  fmap SyncOnceCmd $\n    SyncOnceCliOpts\n      <$> optional (strOption (long \"url\" <> metavar \"URL\" <> help \"Ad-hoc URL to interrogate in an ephemeral tab.\"))\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> optional (strOption (long \"wire-pattern\" <> metavar \"PAT\" <> help \"Pipe-separated URL substrings for CDP response capture.\"))\n      <*> optional (strOption (long \"selector\" <> metavar \"CSS\" <> help \"CSS selector for post-hydration DOM extraction.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> switch (long \"from-db\" <> help \"Interrogate enabled account(s) from PostgreSQL chat.account.\")\n      <*> optional (strOption (long \"account\" <> metavar \"SEL\" <> help \"Select a specific DB account (uid, UUID, vendor:label, or label).\"))"
        )
      , ( "      <*> switch (long \"offline\" <> help \"Verify only the offline SQL DDL contract without connecting to PostgreSQL.\")"
        , "      <*> switch (long \"offline\" <> help \"Verify only the offline SQL DDL contract without connecting to PostgreSQL.\")\n\naccountOptsP :: Parser Command\naccountOptsP =\n  fmap AccountCmd $\n    hsubparser\n      ( command \"add\" (info accountAddP (progDesc \"Register or update a chat account in chat.account.\"))\n          <> command \"list\" (info (AccountListSC <$> switch (long \"due\" <> help \"Show only accounts currently due for polling.\")) (progDesc \"List registered chat accounts.\"))\n          <> command \"enable\" (info (AccountEnableSC <$> strArgument (metavar \"ACCOUNT\" <> help \"Account uid, UUID, vendor:label, or label.\")) (progDesc \"Enable a chat account.\"))\n          <> command \"disable\" (info (AccountDisableSC <$> strArgument (metavar \"ACCOUNT\" <> help \"Account uid, UUID, vendor:label, or label.\")) (progDesc \"Disable a chat account.\"))\n          <> command \"set-locator\" (info (AccountSetLocatorSC <$> strArgument (metavar \"ACCOUNT\") <*> strArgument (metavar \"LOCATOR\" <> help \"Host_B host:port, port, or profile locator.\")) (progDesc \"Update an account's Chromium profile locator.\"))\n          <> command \"reset-auth\" (info (AccountResetAuthSC <$> strArgument (metavar \"ACCOUNT\")) (progDesc \"Clear auth_required state after re-authenticating in Chromium.\"))\n      )\n  where\n    accountAddP :: Parser AccountSubCmd\n    accountAddP =\n      fmap AccountAddSC $\n        AccountAddCliOpts\n          <$> strOption (long \"vendor\" <> metavar \"VENDOR\" <> help \"Vendor slug (google-aimode, openai-chatgpt, anthropic-claude, google-gemini, probe).\")\n          <*> strOption (long \"label\" <> metavar \"LABEL\" <> help \"Human-readable account label (unique per vendor).\")\n          <*> strOption (long \"locator\" <> value \"127.0.0.1:9222\" <> showDefault <> metavar \"LOCATOR\" <> help \"Chromium CDP host:port or local port.\")\n          <*> strOption (long \"url\" <> metavar \"URL\" <> help \"Vendor chat entry URL for this account.\")\n          <*> optional (strOption (long \"wire-pattern\" <> metavar \"PAT\" <> help \"Optional pipe-separated URL substrings for wire capture.\"))\n          <*> optional (strOption (long \"selector\" <> metavar \"CSS\" <> help \"Optional CSS selector for DOM extraction.\"))\n          <*> option auto (long \"interval\" <> value 300 <> showDefault <> metavar \"SEC\" <> help \"Polling interval in seconds.\")\n          <*> option auto (long \"top-k\" <> value 12 <> showDefault <> metavar \"K\" <> help \"Top-K recent sidebar threads to inspect on timestamp-free vendors.\")\n          <*> switch (long \"disabled\" <> help \"Register the account in disabled state initially.\")\n\nqualifyDbOptsP :: Parser Command\nqualifyDbOptsP =\n  fmap QualifyDbCmd $\n    QualifyDbCliOpts\n      <$> strOption (long \"sql-file\" <> value \"Support/001_chat_core.sql\" <> showDefault <> metavar \"SQLFILE\" <> help \"Path to Support/001_chat_core.sql when --apply-schema is used.\")\n      <*> switch (long \"apply-schema\" <> help \"Apply Support/001_chat_core.sql idempotently before running transactional DB qualification.\")"
        )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\nimport qualified Wd02b\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests"
        , "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\nimport qualified Wd02b\nimport qualified Wd02c\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests"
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
    _ -> die "usage: runghc ci/integrate_02c.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "src/Collector/Infra/Store/Statements.hs"
  unless exists (die "Run from extracted col-wd02c directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "Support/001_chat_core.sql"
    , "src/Collector/Core/Model.hs"
    , "src/Collector/Core/Hash.hs"
    , "src/Collector/Infra/Store/SchemaSpec.hs"
    , "src/Commands/QualifySchema.hs"
    , "test/Wd02b.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing COL-WD02-B baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD02-C" readme) (die "COL-WD02-C already applied in target README.md")
  unless (BS.isInfixOf "COL-WD02-B" readme) (die "Expected COL-WD02-B README; verify baseline checkout")

  patched <- forM edits $ \(p, changes) -> do
    old <- BS.readFile (repo </> p)
    decoded <- either (die . show) pure (E.decodeUtf8' old)
    let normalized = T.replace "\r\n" "\n" decoded
    updated <- foldEdits p normalized changes
    pure (p, Just old, E.encodeUtf8 updated)

  paths <- concat <$> mapM walk ["src", "docs", "test", "ci"]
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
          then "installed; run 'stack build', 'stack test', and 'stack exec -- collector qualify-db --apply-schema'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es
