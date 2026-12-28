{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Core.Config
  ( ProbeTargetConfig (..)
  , BrowserConfig (..)
  , DaemonConfig (..)
  , OpsConfig (..)
  , defaultBrowserConf
  , defaultDaemonConf
  , defaultOpsConf
  , toAccountTarget
  , withTargetEndpoint
  , withTargetPort
  ) where

import Collector.Core.Types (AccountTarget (..), VendorId (..))
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import System.FilePath ((</>))

data ProbeTargetConfig = ProbeTargetConfig
  { ptcId :: Text
  , ptcLabel :: Text
  , ptcVendor :: VendorId
  , ptcUrl :: Text
  , ptcCdpHost :: Maybe Text
  , ptcCdpPort :: Maybe Int
  , ptcWirePattern :: Maybe Text
  , ptcDomSelector :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data BrowserConfig = BrowserConfig
  { cdpHostBC :: Text
  , cdpPortBC :: Int
  , binaryBC :: FilePath
  , profileDirBC :: FilePath
  , autoLaunchBC :: Bool
  , headlessBC :: Bool
  , commandTimeoutMsBC :: Int
  , navigationWaitMsBC :: Int
  , maxNetworkBufferMbBC :: Int
  , rewriteWsEndpointBC :: Maybe Bool
  , fixtureBindHostBC :: Maybe Text
  , fixtureHostBC :: Maybe Text
  , fixturePortBC :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data DaemonConfig = DaemonConfig
  { pollIntervalSecDC :: Int
  , jitterSecDC :: Int
  , threadPacingMsDC :: Int
  , maxCyclesDC :: Maybe Int
  , targetsDC :: [ProbeTargetConfig]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data OpsConfig = OpsConfig
  { statusApiEnabledOC :: Bool
  , alertCmdOC :: Maybe FilePath
  , alertCooldownSecOC :: Int
  , maxRetryAttemptsOC :: Int
  , retryBaseDelayMsOC :: Int
  , rssLimitMbOC :: Maybe Int
  , operatorLockFileOC :: Maybe FilePath
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

defaultOpsConf :: OpsConfig
defaultOpsConf =
  OpsConfig
    { statusApiEnabledOC = False
    , alertCmdOC = Nothing
    , alertCooldownSecOC = 1800
    , maxRetryAttemptsOC = 3
    , retryBaseDelayMsOC = 1000
    , rssLimitMbOC = Nothing
    , operatorLockFileOC = Nothing
    }

defaultBrowserConf :: FilePath -> BrowserConfig
defaultBrowserConf homeDir =
  BrowserConfig
    { cdpHostBC = "127.0.0.1"
    , cdpPortBC = 9222
    , binaryBC = "chromium"
    , profileDirBC = homeDir </> "chrome-profile"
    , autoLaunchBC = False
    , headlessBC = False
    , commandTimeoutMsBC = 30000
    , navigationWaitMsBC = 2500
    , maxNetworkBufferMbBC = 64
    , rewriteWsEndpointBC = Nothing
    , fixtureBindHostBC = Nothing
    , fixtureHostBC = Nothing
    , fixturePortBC = Nothing
    }

defaultDaemonConf :: DaemonConfig
defaultDaemonConf =
  DaemonConfig
    { pollIntervalSecDC = 300
    , jitterSecDC = 15
    , threadPacingMsDC = 1500
    , maxCyclesDC = Nothing
    , targetsDC = []
    }

toAccountTarget :: ProbeTargetConfig -> AccountTarget
toAccountTarget ptc =
  AccountTarget
    { targetId = ptc.ptcId
    , targetLabel = ptc.ptcLabel
    , targetVendor = ptc.ptcVendor
    , targetUrl = ptc.ptcUrl
    , targetCdpHost = ptc.ptcCdpHost
    , targetCdpPort = ptc.ptcCdpPort
    , targetWirePattern = ptc.ptcWirePattern
    , targetDomSelector = ptc.ptcDomSelector
    }

withTargetEndpoint :: BrowserConfig -> AccountTarget -> BrowserConfig
withTargetEndpoint bc tgt =
  let bcHost =
        case tgt.targetCdpHost of
          Nothing -> bc
          Just h -> bc {cdpHostBC = h}
   in case tgt.targetCdpPort of
        Nothing -> bcHost
        Just p -> bcHost {cdpPortBC = p}

withTargetPort :: BrowserConfig -> AccountTarget -> BrowserConfig
withTargetPort = withTargetEndpoint
