module Collector.Core.Provider
  ( VendorDriver (..)
  ) where

import Collector.Core.Config (BrowserConfig)
import Collector.Core.Types (AccountTarget, InterrogationBundle, SyncError, VendorId)

data VendorDriver = VendorDriver
  { driverVendor :: VendorId
  , interrogateTarget :: BrowserConfig -> AccountTarget -> IO (Either SyncError InterrogationBundle)
  }
