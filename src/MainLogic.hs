module MainLogic
where

import Data.Text (pack)
import qualified System.Environment as Env

import qualified Options as Opt
import qualified Options.Cli as Opt (CliOptions (..), EnvOptions (..), Command (..))
import qualified Options.ConfFile as Opt (FileOptions (..))
import Commands as Cmd


runWithOptions :: Opt.CliOptions -> Opt.FileOptions -> IO ()
runWithOptions cliOptions fileOptions = do
  -- putStrLn $ "@[runWithOptions] cliOpts: " <> show cliOptions
  -- putStrLn $ "@[runWithOptions] fileOpts: " <> show fileOptions
  case cliOptions.job of
    Nothing -> do
      putStrLn "@[runWithOptions] start on nil command."
    Just aJob -> do
      -- Get environmental context in case it's required in the merge. Done here to keep the merge pure:
      mbHome <- Env.lookupEnv "collectorHOME"
      let
        envOptions = Opt.EnvOptions {
            Opt.appHome = mbHome
            -- TODO: put additional env vars.
          }
        -- switchboard to command executors:
        cmdExecutor =
          case aJob of
            Opt.HelpCmd -> Cmd.helpCmd
            Opt.VersionCmd -> Cmd.versionCmd
            Opt.DaemonCmd dOpts -> Cmd.daemonCmd dOpts
            Opt.SyncOnceCmd sOpts -> Cmd.syncOnceCmd sOpts
            Opt.QualifyCdpCmd qOpts -> Cmd.qualifyCdpCmd qOpts
            Opt.QualifySchemaCmd qsOpts -> Cmd.qualifySchemaCmd qsOpts
            Opt.AccountCmd aOpts -> Cmd.accountCmd aOpts
            Opt.QualifyDbCmd qdOpts -> Cmd.qualifyDbCmd qdOpts
            Opt.QualifyStorageCmd qstOpts -> Cmd.qualifyStorageCmd qstOpts
            Opt.QualifyAiModeCmd qaOpts -> Cmd.qualifyAiModeCmd qaOpts
            Opt.QualifyOpenAiCmd qoOpts -> Cmd.qualifyOpenAiCmd qoOpts
            Opt.QualifyClaudeCmd qclOpts -> Cmd.qualifyClaudeCmd qclOpts
            Opt.QualifyOpsCmd qopOpts -> Cmd.qualifyOpsCmd qopOpts
            Opt.FixGgAiTimingCmd fgtOpts -> Cmd.fixGgAiTimingCmd fgtOpts
      rtOptions <- Opt.mergeOptions cliOptions fileOptions envOptions
      result <- cmdExecutor rtOptions
      -- TODO: return a properly kind of conclusion.
      pure ()
