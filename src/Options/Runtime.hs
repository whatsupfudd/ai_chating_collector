module Options.Runtime (defaultRun, RunOptions (..), PgDbConfig (..), defaultPgDbConf, S3Config (..), defaultS3Conf) where
-- import Data.Int (Int)

import Data.Text (Text)

import HttpSup.CorsPolicy (CORSConfig, defaultCorsPolicy)
import DB.Connect (PgDbConfig (..), defaultPgDbConf)
import S3.Types (S3Config (..), defaultS3Conf)
import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..), OpsConfig (..), defaultBrowserConf, defaultDaemonConf, defaultOpsConf)


data RunOptions = RunOptions {
    debug :: Int
    , corsPolicy :: Maybe CORSConfig
    , jwkConfFile :: Maybe FilePath
    , serverPort :: Int
    , serverHost :: Text
    , pgDbConf :: PgDbConfig
    , s3store :: Maybe S3Config
    , browserConf :: BrowserConfig
    , daemonConf :: DaemonConfig
    , opsConf :: OpsConfig
  }
  deriving (Show)

defaultRun :: FilePath -> Text -> Int -> RunOptions
defaultRun homeDir server port =
  RunOptions {
    debug = 0
    , corsPolicy = Just defaultCorsPolicy
    , jwkConfFile = Just (homeDir <> "/jwkConf.json")
    , serverHost = server
    , serverPort = port
    , pgDbConf = defaultPgDbConf
    , s3store = Nothing
    , browserConf = defaultBrowserConf homeDir
    , daemonConf = defaultDaemonConf
    , opsConf = defaultOpsConf
  }
