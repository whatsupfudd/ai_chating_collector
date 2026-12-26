module OmniSync.Core.Types where

import Data.Text (Text)
import Data.Time (UTCTime)

data VendorId
  = GoogleAiMode
  | GoogleGemini
  | OpenAiChatGpt
  | AnthropicClaude
  deriving (Eq, Ord, Show, Read)

vendorSlug :: VendorId -> Text
vendorSlug GoogleAiMode    = "google-aimode"
vendorSlug GoogleGemini    = "google-gemini"
vendorSlug OpenAiChatGpt   = "openai-chatgpt"
vendorSlug AnthropicClaude = "anthropic-claude"

-- | Lightweight sidebar discovery record used before full thread hydration/fetch.
data ThreadSummary = ThreadSummary
  { tsVendor     :: VendorId
  , tsRawId      :: Text          -- Native UUID (OpenAI/Claude/Gemini) or canonical URL key (AI Mode)
  , tsUrl        :: Text
  , tsTitle      :: Text
  , tsRemoteMod  :: Maybe Double  -- Populated natively by OpenAI (update_time) & Claude (updated_at)
  }
  deriving (Eq, Show)

data SyncError
  = AuthChallengeDetected VendorId Text -- Signals operator to attach via Xpra/VNC
  | CdpTransportError Text
  | ParseFailure VendorId Text
  | DocimpHookFailed FilePath Int Text
  deriving (Eq, Show)
