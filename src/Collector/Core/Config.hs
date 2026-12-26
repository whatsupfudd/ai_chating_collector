{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Core.Config
  ( ProbeTargetConfig (..)
  , BrowserConfig (..)
  , DaemonConfig (..)
  , defaultBrowserConf
  , defaultDaemonConf
  , toAccountTarget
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
    , targetCdpPort = ptc.ptcCdpPort
    , targetWirePattern = ptc.ptcWirePattern
    , targetDomSelector = ptc.ptcDomSelector
    }

withTargetPort :: BrowserConfig -> AccountTarget -> BrowserConfig
withTargetPort bc tgt =
  case tgt.targetCdpPort of
    Nothing -> bc
    Just p -> bc {cdpPortBC = p}
