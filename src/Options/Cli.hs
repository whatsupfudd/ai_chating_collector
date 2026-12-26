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
  }
  deriving stock (Show)

data SyncOnceCliOpts = SyncOnceCliOpts {
    targetUrlSCO :: Maybe Text
  , cdpHostSCO :: Maybe Text
  , cdpPortSCO :: Maybe Int
  , wirePatternSCO :: Maybe Text
  , domSelectorSCO :: Maybe Text
  , autoLaunchSCO :: Bool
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

data Command =
  HelpCmd
  | VersionCmd
  | DaemonCmd DaemonCliOpts
  | SyncOnceCmd SyncOnceCliOpts
  | QualifyCdpCmd QualifyCdpCliOpts
  | QualifySchemaCmd QualifySchemaCliOpts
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
