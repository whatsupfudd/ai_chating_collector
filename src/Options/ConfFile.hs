{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Options.ConfFile where

import qualified Control.Exception as Cexc
import qualified Data.Aeson as Aes
import Data.Text (Text)
import GHC.Generics
import qualified System.Directory as Sdir
import qualified System.Environment as Senv
import qualified System.FilePath.Posix as Spsx
import qualified System.IO.Error as Serr

import qualified Data.Yaml as Yaml


data PgDbOpts = PgDbOpts {
  port :: Maybe Int
  , host :: Maybe String
  , user :: Maybe String
  , passwd :: Maybe String
  , dbase :: Maybe String
  , poolSize :: Maybe Int
  , poolTimeOut :: Maybe Int
}
  deriving stock (Show, Generic)


data ServerOpts = ServerOpts {
    port :: Maybe Int
  , host :: Maybe Text
  , cache :: Maybe FilePath
  }
  deriving stock (Show, Generic)

data JwtOpts = JwtOpts {
    jEnabled :: Maybe Bool
  , keyFile :: Maybe FilePath
  }
  deriving stock (Show, Generic)

data CorsOpts = CorsOpts {
    oEnabled :: Maybe Bool
  , allowed :: Maybe [String]
  }
  deriving stock (Show, Generic)

data S3Options = S3Options {
    accessKey :: Maybe Text
  , secretKey :: Maybe Text
  , host :: Maybe Text
  , region :: Maybe Text
  , bucket :: Maybe Text
  }
  deriving stock (Show, Generic)

data BrowserOpts = BrowserOpts {
    cdpHost :: Maybe Text
  , cdpPort :: Maybe Int
  , binary :: Maybe FilePath
  , profileDir :: Maybe FilePath
  , autoLaunch :: Maybe Bool
  , headless :: Maybe Bool
  , commandTimeoutMs :: Maybe Int
  , navigationWaitMs :: Maybe Int
  , maxNetworkBufferMb :: Maybe Int
  , rewriteWsEndpoint :: Maybe Bool
  , fixtureBindHost :: Maybe Text
  , fixtureHost :: Maybe Text
  , fixturePort :: Maybe Int
  }
  deriving stock (Show, Generic)

data ProbeTargetOpts = ProbeTargetOpts {
    id :: Maybe Text
  , label :: Maybe Text
  , vendor :: Maybe Text
  , url :: Text
  , cdpHost :: Maybe Text
  , cdpPort :: Maybe Int
  , wirePattern :: Maybe Text
  , domSelector :: Maybe Text
  }
  deriving stock (Show, Generic)

data DaemonOpts = DaemonOpts {
    pollIntervalSec :: Maybe Int
  , jitterSec :: Maybe Int
  , threadPacingMs :: Maybe Int
  , maxCycles :: Maybe Int
  , targets :: Maybe [ProbeTargetOpts]
  }
  deriving stock (Show, Generic)

data OpsOpts = OpsOpts {
    statusApiEnabled :: Maybe Bool
  , alertCmd :: Maybe FilePath
  , alertCooldownSec :: Maybe Int
  , maxRetryAttempts :: Maybe Int
  , retryBaseDelayMs :: Maybe Int
  , rssLimitMb :: Maybe Int
  , operatorLockFile :: Maybe FilePath
  }
  deriving stock (Show, Generic)

data FileOptions = FileOptions {
  debug :: Maybe Int
  , primaryLocale :: Maybe String
  , db :: Maybe PgDbOpts
  , server :: Maybe ServerOpts
  , jwt :: Maybe JwtOpts
  , cors :: Maybe CorsOpts
  , s3store :: Maybe S3Options
  , browser :: Maybe BrowserOpts
  , daemon :: Maybe DaemonOpts
  , ops :: Maybe OpsOpts
 }
 deriving stock (Show, Generic)


defaultBrowserOpts :: BrowserOpts
defaultBrowserOpts =
  BrowserOpts
    { cdpHost = Nothing
    , cdpPort = Nothing
    , binary = Nothing
    , profileDir = Nothing
    , autoLaunch = Nothing
    , headless = Nothing
    , commandTimeoutMs = Nothing
    , navigationWaitMs = Nothing
    , maxNetworkBufferMb = Nothing
    , rewriteWsEndpoint = Nothing
    , fixtureBindHost = Nothing
    , fixtureHost = Nothing
    , fixturePort = Nothing
    }

defaultFileOptions :: FileOptions
defaultFileOptions =
  FileOptions
    { debug = Nothing
    , primaryLocale = Nothing
    , db = Nothing
    , server = Nothing
    , jwt = Nothing
    , cors = Nothing
    , s3store = Nothing
    , browser = Nothing
    , daemon = Nothing
    , ops = Nothing
    }

defaultConfName :: FilePath
-- HERE: modify config file to .config/collector.yaml or .collector/config.yaml
defaultConfName = ".fudd/collector/config.yaml"


defaultConfigFilePath :: IO (Either String FilePath)
defaultConfigFilePath = do
  eiHomeDir <- Cexc.try $ Sdir.getHomeDirectory :: IO (Either Serr.IOError FilePath)
  case eiHomeDir of
    Left err -> pure . Left $ "@[defaultConfigFilePath] err: " <> show err
    Right aPath -> pure . Right $ Spsx.joinPath [aPath, defaultConfName]


-- YAML support:
instance Aes.FromJSON FileOptions
instance Aes.FromJSON PgDbOpts
instance Aes.FromJSON ServerOpts
instance Aes.FromJSON JwtOpts
instance Aes.FromJSON CorsOpts
instance Aes.FromJSON S3Options
instance Aes.FromJSON BrowserOpts
instance Aes.FromJSON ProbeTargetOpts
instance Aes.FromJSON DaemonOpts
instance Aes.FromJSON OpsOpts

parseFileOptions :: FilePath -> IO (Either String FileOptions)
parseFileOptions filePath =
  let
    fileExt = Spsx.takeExtension filePath
  in case fileExt of
    ".yaml" -> do
      eiRez <- Yaml.decodeFileEither filePath
      case eiRez of
        Left err -> pure . Left $ "@[parseYaml] err: " <> show err
        Right aContent ->
          {- HERE: add new parameters processing:
          Eg:
          case aContent.rootDir of
            Nothing -> pure $ Right aContent
            Just aVal -> case head aVal of
                '$' -> do
                  eiEnvValue <- Cexc.try $ Senv.getEnv (tail aVal) :: IO (Either Serr.IOError String)
                  case eiEnvValue of
                    Left err -> pure . Right $ aContent { rootDir = Nothing }
                    Right aVal -> pure . Right $ aContent { rootDir = Just aVal }
                _ -> pure . Right $ aContent { rootDir = Just aVal }
          -}
          -- HERE: modify based on new parameters processing:
          pure $ Right aContent
    _ -> pure . Left $ "@[parseFileOptions] unknown conf-file extension: " <> fileExt
