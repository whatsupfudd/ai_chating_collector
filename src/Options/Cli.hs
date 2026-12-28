{-# LANGUAGE DerivingStrategies #-}

module Options.Cli where

import Data.Text (Text)
import Options.Applicative


newtype EnvOptions = EnvOptions {
    appHome :: Maybe FilePath
  }

data CliOptions = CliOptions {
  debug :: Maybe Int
  , configFile :: Maybe FilePath
  , job :: Maybe Command
 }
 deriving stock (Show)

data GlobalOptions = GlobalOptions {
  confPathGO :: String
  , debugGO :: String
  }

data DaemonCliOpts = DaemonCliOpts {
    cyclesDCO :: Maybe Int
  , intervalSecDCO :: Maybe Int
  , cdpHostDCO :: Maybe Text
  , cdpPortDCO :: Maybe Int
  , autoLaunchDCO :: Bool
  , fromDbDCO :: Bool
  , accountFilterDCO :: Maybe Text
  , serveStatusDCO :: Bool
  }
  deriving stock (Show)

data SyncOnceCliOpts = SyncOnceCliOpts {
    targetUrlSCO :: Maybe Text
  , cdpHostSCO :: Maybe Text
  , cdpPortSCO :: Maybe Int
  , wirePatternSCO :: Maybe Text
  , domSelectorSCO :: Maybe Text
  , autoLaunchSCO :: Bool
  , fromDbSCO :: Bool
  , accountFilterSCO :: Maybe Text
  }
  deriving stock (Show)

data QualifyCdpCliOpts = QualifyCdpCliOpts {
    cdpHostQCO :: Maybe Text
  , cdpPortQCO :: Maybe Int
  , cyclesQCO :: Int
  , intervalSecQCO :: Int
  , autoLaunchQCO :: Bool
  , fixtureHostQCO :: Maybe Text
  , fixtureBindQCO :: Maybe Text
  , fixturePortQCO :: Maybe Int
  }
  deriving stock (Show)

data QualifySchemaCliOpts = QualifySchemaCliOpts {
    sqlFileQSO :: FilePath
  , applyDdlQSO :: Bool
  , offlineOnlyQSO :: Bool
  }
  deriving stock (Show)

data AccountAddCliOpts = AccountAddCliOpts {
    vendorAAO :: Text
  , labelAAO :: Text
  , locatorAAO :: Text
  , entryUrlAAO :: Text
  , wirePatternAAO :: Maybe Text
  , domSelectorAAO :: Maybe Text
  , intervalSecAAO :: Int
  , topKRecentAAO :: Int
  , disabledAAO :: Bool
  }
  deriving stock (Show)

data AccountSubCmd
  = AccountAddSC AccountAddCliOpts
  | AccountListSC Bool
  | AccountEnableSC Text
  | AccountDisableSC Text
  | AccountSetLocatorSC Text Text
  | AccountResetAuthSC Text
  deriving stock (Show)

data QualifyDbCliOpts = QualifyDbCliOpts {
    sqlFileQDO :: FilePath
  , applySchemaQDO :: Bool
  }
  deriving stock (Show)

data QualifyStorageCliOpts = QualifyStorageCliOpts {
    sqlFileQSTO :: FilePath
  , applySchemaQSTO :: Bool
  , skipCdpQSTO :: Bool
  , cdpHostQSTO :: Maybe Text
  , cdpPortQSTO :: Maybe Int
  , autoLaunchQSTO :: Bool
  , fixtureHostQSTO :: Maybe Text
  , fixtureBindQSTO :: Maybe Text
  , fixturePortQSTO :: Maybe Int
  }
  deriving stock (Show)

data QualifyAiModeCliOpts = QualifyAiModeCliOpts {
    ndjsonFileQAO :: Maybe FilePath
  , sqlFileQAO :: FilePath
  , applySchemaQAO :: Bool
  , skipS3QAO :: Bool
  , cdpHostQAO :: Maybe Text
  , cdpPortQAO :: Maybe Int
  , autoLaunchQAO :: Bool
  , fixtureHostQAO :: Maybe Text
  , fixtureBindQAO :: Maybe Text
  , fixturePortQAO :: Maybe Int
  }
  deriving stock (Show)

data Command =
  HelpCmd
  | VersionCmd
  | DaemonCmd DaemonCliOpts
  | SyncOnceCmd SyncOnceCliOpts
  | QualifyCdpCmd QualifyCdpCliOpts
  | QualifySchemaCmd QualifySchemaCliOpts
  | AccountCmd AccountSubCmd
  | QualifyDbCmd QualifyDbCliOpts
  | QualifyStorageCmd QualifyStorageCliOpts
  | QualifyAiModeCmd QualifyAiModeCliOpts
  | QualifyOpenAiCmd QualifyOpenAiCliOpts
  | QualifyClaudeCmd QualifyClaudeCliOpts
  | QualifyOpsCmd QualifyOpsCliOpts
  | FixGgAiTimingCmd FixGgAiTimingCliOpts
  deriving stock (Show)

data FixGgAiTimingCliOpts = FixGgAiTimingCliOpts {
    accountFilterFGTO :: Maybe Text
  , dryRunFGTO :: Bool
  , limitFGTO :: Maybe Int
  }
  deriving stock (Show)

data QualifyOpsCliOpts = QualifyOpsCliOpts {
    sqlFileQOO :: FilePath
  , applySchemaQOO :: Bool
  }
  deriving stock (Show)

data QualifyClaudeCliOpts = QualifyClaudeCliOpts {
    jsonFileQCL :: Maybe FilePath
  , sqlFileQCL :: FilePath
  , applySchemaQCL :: Bool
  , skipS3QCL :: Bool
  , cdpHostQCL :: Maybe Text
  , cdpPortQCL :: Maybe Int
  , autoLaunchQCL :: Bool
  , fixtureHostQCL :: Maybe Text
  , fixtureBindQCL :: Maybe Text
  , fixturePortQCL :: Maybe Int
  }
  deriving stock (Show)

data QualifyOpenAiCliOpts = QualifyOpenAiCliOpts {
    jsonFileQOAI :: Maybe FilePath
  , sqlFileQOAI :: FilePath
  , applySchemaQOAI :: Bool
  , skipS3QOAI :: Bool
  , cdpHostQOAI :: Maybe Text
  , cdpPortQOAI :: Maybe Int
  , autoLaunchQOAI :: Bool
  , fixtureHostQOAI :: Maybe Text
  , fixtureBindQOAI :: Maybe Text
  , fixturePortQOAI :: Maybe Int
  }
  deriving stock (Show)

{- HERE: Additional structures for holding new command parameters:
Eg:
data ImportOpts = ImportOpts {
    taxonomy :: Text
    , path :: Text
  }
-}

parseCliOptions :: IO (Either String CliOptions)
parseCliOptions =
  Right <$> execParser parser

parser :: ParserInfo CliOptions
parser =
  info (helper <*> argumentsP) $
    fullDesc <> progDesc "collector." <> header "collector - ."


argumentsP :: Parser CliOptions
argumentsP = do
  buildOptions <$> globConfFileDef <*> hsubparser commandDefs
  where
    buildOptions :: GlobalOptions -> Command -> CliOptions
    buildOptions globs cmd =
      let
        mbConfPath = case globs.confPathGO of
          "" -> Nothing
          aValue -> Just aValue
        mbDebug = case globs.debugGO of
          "" -> Nothing
          aValue -> Just (read aValue :: Int)
      in
      CliOptions {
        debug = mbDebug
        , configFile = mbConfPath
        , job = Just cmd
      }


globConfFileDef :: Parser GlobalOptions
globConfFileDef =
  GlobalOptions <$>
    strOption (
      long "config"
      <> short 'c'
      <> metavar "collectorCONF"
      <> value ""
      <> showDefault
      <> help "Global config file (default is ~/.fudd/collector/config.yaml)."
    )
    <*>
    strOption (
      long "debug"
      <> short 'd'
      <> metavar "DEBUGLVL"
      <> value ""
      <> showDefault
      <> help "Global debug state."
    )


commandDefs :: Mod CommandFields Command
commandDefs =
  let
    cmdArray = [
      ("help", pure HelpCmd, "Help about any command.")
      , ("version", pure VersionCmd, "Shows the version number of importer.")
      , ("daemon", daemonOptsP, "Run the periodic Chromium CDP interrogation daemon.")
      , ("sync-once", syncOnceOptsP, "Execute a single Chromium CDP interrogation pass.")
      , ("qualify-cdp", qualifyCdpOptsP, "Qualify live Chromium CDP interrogation against an embedded SPA fixture.")
      , ("qualify-schema", qualifySchemaOptsP, "Verify Support/001_chat_core.sql and live PostgreSQL chat.* catalog.")
      , ("account", accountOptsP, "Manage registered vendor chat accounts in PostgreSQL (chat.account).")
      , ("qualify-db", qualifyDbOptsP, "Qualify live PostgreSQL repositories and non-alternating sequence delta storage.")
      , ("qualify-storage", qualifyStorageOptsP, "Qualify minio-hs S3 raw vault, SHA-256 deduplication, and dual S3/PostgreSQL persistence.")
      , ("qualify-aimode", qualifyAiModeOptsP, "Qualify Google Search AI Mode extraction, S3 archival, and incremental updates.")
      , ("qualify-openai", qualifyOpenAiOptsP, "Qualify OpenAI ChatGPT extraction, watermark skipping, and branch-switch archival.")
      , ("qualify-claude", qualifyClaudeOptsP, "Qualify Anthropic Claude extraction, ISO watermark skipping, and branch-switch archival.")
      , ("qualify-ops", qualifyOpsOptsP, "Qualify Linux background ops: Status API (/health, /accounts/status, /resume) & auth circuit breakers.")
      , ("fix-ggai-timing", fixGgAiTimingOptsP, "Backfill Google AI Mode conversation & message remote timestamps from archived S3 raw captures.")
      ]
    (headArray, tailArray) = case cmdArray of
      aHead : aTail -> (aHead, aTail)
      [] -> (("", pure HelpCmd, ""), [])
  in
    foldl (\accum aCmd -> (cmdBuilder aCmd) <> accum) (cmdBuilder headArray) tailArray
  where
    cmdBuilder (label, cmdDef, desc) =
      command label (info cmdDef (progDesc desc))

daemonOptsP :: Parser Command
daemonOptsP =
  fmap DaemonCmd $
    DaemonCliOpts
      <$> optional (option auto (long "cycles" <> metavar "N" <> help "Stop after N poll cycles (default: continuous)."))
      <*> optional (option auto (long "interval" <> metavar "SEC" <> help "Override poll interval in seconds."))
      <*> optional (strOption (long "cdp-host" <> metavar "HOST" <> help "Override Chromium remote debugging host (Host_B IP or hostname)."))
      <*> optional (option auto (long "cdp-port" <> metavar "PORT" <> help "Override Chromium remote debugging port."))
      <*> switch (long "auto-launch" <> help "Spawn Chromium automatically if local CDP port is not listening.")
      <*> switch (long "from-db" <> help "Poll due accounts registered in PostgreSQL chat.account.")
      <*> optional (strOption (long "account" <> metavar "SEL" <> help "Restrict DB polling to one account (uid, UUID, vendor:label, or label)."))
      <*> switch (long "serve-status" <> help "Expose the local Status & Control HTTP API alongside the DB daemon loop.")

syncOnceOptsP :: Parser Command
syncOnceOptsP =
  fmap SyncOnceCmd $
    SyncOnceCliOpts
      <$> optional (strOption (long "url" <> metavar "URL" <> help "Ad-hoc URL to interrogate in an ephemeral tab."))
      <*> optional (strOption (long "cdp-host" <> metavar "HOST" <> help "Override Chromium remote debugging host (Host_B IP or hostname)."))
      <*> optional (option auto (long "cdp-port" <> metavar "PORT" <> help "Override Chromium remote debugging port."))
      <*> optional (strOption (long "wire-pattern" <> metavar "PAT" <> help "Pipe-separated URL substrings for CDP response capture."))
      <*> optional (strOption (long "selector" <> metavar "CSS" <> help "CSS selector for post-hydration DOM extraction."))
      <*> switch (long "auto-launch" <> help "Spawn Chromium automatically if local CDP port is not listening.")
      <*> switch (long "from-db" <> help "Interrogate enabled account(s) from PostgreSQL chat.account.")
      <*> optional (strOption (long "account" <> metavar "SEL" <> help "Select a specific DB account (uid, UUID, vendor:label, or label)."))

qualifyCdpOptsP :: Parser Command
qualifyCdpOptsP =
  fmap QualifyCdpCmd $
    QualifyCdpCliOpts
      <$> optional (strOption (long "cdp-host" <> metavar "HOST" <> help "Override Chromium remote debugging host (Host_B IP or hostname)."))
      <*> optional (option auto (long "cdp-port" <> metavar "PORT" <> help "Override Chromium remote debugging port."))
      <*> option auto (long "cycles" <> value 3 <> showDefault <> metavar "N" <> help "Number of SPA qualification cycles.")
      <*> option auto (long "interval" <> value 1 <> showDefault <> metavar "SEC" <> help "Delay in seconds between qualification cycles.")
      <*> switch (long "auto-launch" <> help "Spawn Chromium automatically if local CDP port is not listening.")
      <*> optional (strOption (long "fixture-host" <> metavar "HOST" <> help "Host_A IP/hostname advertised to remote Chromium on Host_B."))
      <*> optional (strOption (long "fixture-bind" <> metavar "ADDR" <> help "Local interface address for Host_A fixture server (e.g. 0.0.0.0)."))
      <*> optional (option auto (long "fixture-port" <> metavar "PORT" <> help "Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R)."))

qualifySchemaOptsP :: Parser Command
qualifySchemaOptsP =
  fmap QualifySchemaCmd $
    QualifySchemaCliOpts
      <$> strOption (long "sql-file" <> value "Support/001_chat_core.sql" <> showDefault <> metavar "SQLFILE" <> help "Path to the COL-WD02-B PostgreSQL DDL script.")
      <*> switch (long "apply" <> help "Execute the DDL script idempotently on PostgreSQL before inspecting pg_catalog.")
      <*> switch (long "offline" <> help "Verify only the offline SQL DDL contract without connecting to PostgreSQL.")

accountOptsP :: Parser Command
accountOptsP =
  fmap AccountCmd $
    hsubparser
      ( command "add" (info accountAddP (progDesc "Register or update a chat account in chat.account."))
          <> command "list" (info (AccountListSC <$> switch (long "due" <> help "Show only accounts currently due for polling.")) (progDesc "List registered chat accounts."))
          <> command "enable" (info (AccountEnableSC <$> strArgument (metavar "ACCOUNT" <> help "Account uid, UUID, vendor:label, or label.")) (progDesc "Enable a chat account."))
          <> command "disable" (info (AccountDisableSC <$> strArgument (metavar "ACCOUNT" <> help "Account uid, UUID, vendor:label, or label.")) (progDesc "Disable a chat account."))
          <> command "set-locator" (info (AccountSetLocatorSC <$> strArgument (metavar "ACCOUNT") <*> strArgument (metavar "LOCATOR" <> help "Host_B host:port, port, or profile locator.")) (progDesc "Update an account's Chromium profile locator."))
          <> command "reset-auth" (info (AccountResetAuthSC <$> strArgument (metavar "ACCOUNT")) (progDesc "Clear auth_required state after re-authenticating in Chromium."))
      )
  where
    accountAddP :: Parser AccountSubCmd
    accountAddP =
      fmap AccountAddSC $
        AccountAddCliOpts
          <$> strOption (long "vendor" <> metavar "VENDOR" <> help "Vendor slug (google-aimode, openai-chatgpt, anthropic-claude, google-gemini, probe).")
          <*> strOption (long "label" <> metavar "LABEL" <> help "Human-readable account label (unique per vendor).")
          <*> strOption (long "locator" <> value "127.0.0.1:9222" <> showDefault <> metavar "LOCATOR" <> help "Chromium CDP host:port or local port.")
          <*> strOption (long "url" <> metavar "URL" <> help "Vendor chat entry URL for this account.")
          <*> optional (strOption (long "wire-pattern" <> metavar "PAT" <> help "Optional pipe-separated URL substrings for wire capture."))
          <*> optional (strOption (long "selector" <> metavar "CSS" <> help "Optional CSS selector for DOM extraction."))
          <*> option auto (long "interval" <> value 300 <> showDefault <> metavar "SEC" <> help "Polling interval in seconds.")
          <*> option auto (long "top-k" <> value 12 <> showDefault <> metavar "K" <> help "Top-K recent sidebar threads to inspect on timestamp-free vendors.")
          <*> switch (long "disabled" <> help "Register the account in disabled state initially.")

qualifyDbOptsP :: Parser Command
qualifyDbOptsP =
  fmap QualifyDbCmd $
    QualifyDbCliOpts
      <$> strOption (long "sql-file" <> value "Support/001_chat_core.sql" <> showDefault <> metavar "SQLFILE" <> help "Path to Support/001_chat_core.sql when --apply-schema is used.")
      <*> switch (long "apply-schema" <> help "Apply Support/001_chat_core.sql idempotently before running transactional DB qualification.")

qualifyStorageOptsP :: Parser Command
qualifyStorageOptsP =
  fmap QualifyStorageCmd $
    QualifyStorageCliOpts
      <$> strOption (long "sql-file" <> value "Support/001_chat_core.sql" <> showDefault <> metavar "SQLFILE" <> help "Path to Support/001_chat_core.sql when --apply-schema is used.")
      <*> switch (long "apply-schema" <> help "Apply Support/001_chat_core.sql idempotently before running dual-store qualification.")
      <*> switch (long "skip-cdp" <> help "Qualify S3 + PostgreSQL vault and deduplication without requiring a live Chromium CDP target.")
      <*> optional (strOption (long "cdp-host" <> metavar "HOST" <> help "Override Chromium remote debugging host (Host_B IP or hostname)."))
      <*> optional (option auto (long "cdp-port" <> metavar "PORT" <> help "Override Chromium remote debugging port."))
      <*> switch (long "auto-launch" <> help "Spawn Chromium automatically if local CDP port is not listening.")
      <*> optional (strOption (long "fixture-host" <> metavar "HOST" <> help "Host_A IP/hostname advertised to remote Chromium on Host_B."))
      <*> optional (strOption (long "fixture-bind" <> metavar "ADDR" <> help "Local interface address for Host_A fixture server (e.g. 0.0.0.0)."))
      <*> optional (option auto (long "fixture-port" <> metavar "PORT" <> help "Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R)."))

qualifyAiModeOptsP :: Parser Command
qualifyAiModeOptsP =
  fmap QualifyAiModeCmd $
    QualifyAiModeCliOpts
      <$> optional (strOption (long "ndjson" <> metavar "FILE" <> help "Offline mode: verify decoding against a captured AI Mode .ndjson file."))
      <*> strOption (long "sql-file" <> value "Support/001_chat_core.sql" <> showDefault <> metavar "SQLFILE" <> help "Path to Support/001_chat_core.sql when --apply-schema is used.")
      <*> switch (long "apply-schema" <> help "Apply Support/001_chat_core.sql idempotently before running live qualification.")
      <*> switch (long "skip-s3" <> help "Run live CDP -> PostgreSQL AI Mode qualification without S3 uploads.")
      <*> optional (strOption (long "cdp-host" <> metavar "HOST" <> help "Override Chromium remote debugging host (Host_B IP or hostname)."))
      <*> optional (option auto (long "cdp-port" <> metavar "PORT" <> help "Override Chromium remote debugging port."))
      <*> switch (long "auto-launch" <> help "Spawn Chromium automatically if local CDP port is not listening.")
      <*> optional (strOption (long "fixture-host" <> metavar "HOST" <> help "Host_A IP/hostname advertised to remote Chromium on Host_B."))
      <*> optional (strOption (long "fixture-bind" <> metavar "ADDR" <> help "Local interface address for Host_A fixture server (e.g. 0.0.0.0)."))
      <*> optional (option auto (long "fixture-port" <> metavar "PORT" <> help "Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R)."))

qualifyOpenAiOptsP :: Parser Command
qualifyOpenAiOptsP =
  fmap QualifyOpenAiCmd $
    QualifyOpenAiCliOpts
      <$> optional (strOption (long "json" <> metavar "FILE" <> help "Offline mode: verify decoding against a single OpenAI conversation JSON or conversations.json export."))
      <*> strOption (long "sql-file" <> value "Support/001_chat_core.sql" <> showDefault <> metavar "SQLFILE" <> help "Path to Support/001_chat_core.sql when --apply-schema is used.")
      <*> switch (long "apply-schema" <> help "Apply Support/001_chat_core.sql idempotently before running live qualification.")
      <*> switch (long "skip-s3" <> help "Run live CDP -> PostgreSQL OpenAI qualification without S3 uploads.")
      <*> optional (strOption (long "cdp-host" <> metavar "HOST" <> help "Override Chromium remote debugging host (Host_B IP or hostname)."))
      <*> optional (option auto (long "cdp-port" <> metavar "PORT" <> help "Override Chromium remote debugging port."))
      <*> switch (long "auto-launch" <> help "Spawn Chromium automatically if local CDP port is not listening.")
      <*> optional (strOption (long "fixture-host" <> metavar "HOST" <> help "Host_A IP/hostname advertised to remote Chromium on Host_B."))
      <*> optional (strOption (long "fixture-bind" <> metavar "ADDR" <> help "Local interface address for Host_A fixture server (e.g. 0.0.0.0)."))
      <*> optional (option auto (long "fixture-port" <> metavar "PORT" <> help "Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R)."))

qualifyClaudeOptsP :: Parser Command
qualifyClaudeOptsP =
  fmap QualifyClaudeCmd $
    QualifyClaudeCliOpts
      <$> optional (strOption (long "json" <> metavar "FILE" <> help "Offline mode: verify decoding against a single Claude thread JSON or conversations.json export."))
      <*> strOption (long "sql-file" <> value "Support/001_chat_core.sql" <> showDefault <> metavar "SQLFILE" <> help "Path to Support/001_chat_core.sql when --apply-schema is used.")
      <*> switch (long "apply-schema" <> help "Apply Support/001_chat_core.sql idempotently before running live qualification.")
      <*> switch (long "skip-s3" <> help "Run live CDP -> PostgreSQL Claude qualification without S3 uploads.")
      <*> optional (strOption (long "cdp-host" <> metavar "HOST" <> help "Override Chromium remote debugging host (Host_B IP or hostname)."))
      <*> optional (option auto (long "cdp-port" <> metavar "PORT" <> help "Override Chromium remote debugging port."))
      <*> switch (long "auto-launch" <> help "Spawn Chromium automatically if local CDP port is not listening.")
      <*> optional (strOption (long "fixture-host" <> metavar "HOST" <> help "Host_A IP/hostname advertised to remote Chromium on Host_B."))
      <*> optional (strOption (long "fixture-bind" <> metavar "ADDR" <> help "Local interface address for Host_A fixture server (e.g. 0.0.0.0)."))
      <*> optional (option auto (long "fixture-port" <> metavar "PORT" <> help "Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R)."))

qualifyOpsOptsP :: Parser Command
qualifyOpsOptsP =
  fmap QualifyOpsCmd $
    QualifyOpsCliOpts
      <$> strOption (long "sql-file" <> value "Support/001_chat_core.sql" <> showDefault <> metavar "SQLFILE" <> help "Path to Support/001_chat_core.sql when --apply-schema is used.")
      <*> switch (long "apply-schema" <> help "Apply Support/001_chat_core.sql idempotently before running live ops qualification.")

fixGgAiTimingOptsP :: Parser Command
fixGgAiTimingOptsP =
  fmap FixGgAiTimingCmd $
    FixGgAiTimingCliOpts
      <$> optional (strOption (long "account" <> metavar "SEL" <> help "Restrict backfill to one google-aimode account (uid, UUID, vendor:label, or label)."))
      <*> switch (long "dry-run" <> help "Scan S3 and report timestamp changes without modifying PostgreSQL.")
      <*> optional (option auto (long "limit" <> metavar "N" <> help "Process at most N conversations (useful for spot-checking before a full backfill)."))
