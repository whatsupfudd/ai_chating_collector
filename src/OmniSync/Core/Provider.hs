module OmniSync.Core.Provider where

import OmniSync.Core.OaiIr (OaiConversation)
import OmniSync.Core.Types (SyncError, ThreadSummary, VendorId)
import OmniSync.Infra.Browser.CdpClient (CdpEnv)

-- | Uniform interface implemented by every vendor package under OmniSync.Vendors.*
data ProviderAdapter = ProviderAdapter
  { adapterVendor    :: VendorId
  , checkSession     :: CdpEnv -> IO (Either SyncError ())
  , discoverThreads  :: CdpEnv -> IO (Either SyncError [ThreadSummary])
  , fetchAndNormalize :: CdpEnv -> ThreadSummary -> IO (Either SyncError OaiConversation)
  }
