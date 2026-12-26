{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Core.Types
  ( VendorId (..)
  , vendorSlug
  , parseVendorId
  , AuthStatus (..)
  , CapturedWireFrame (..)
  , AccountTarget (..)
  , InterrogationReport (..)
  , InterrogationBundle (..)
  , CdpError (..)
  , SyncError (..)
  , renderCdpError
  , renderSyncError
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import GHC.Generics (Generic)

data VendorId
  = GoogleAiMode
  | OpenAiChatGpt
  | AnthropicClaude
  | GoogleGemini
  | ProbeVendor
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (FromJSON, ToJSON)

vendorSlug :: VendorId -> Text
vendorSlug v =
  case v of
    GoogleAiMode -> "google-aimode"
    OpenAiChatGpt -> "openai-chatgpt"
    AnthropicClaude -> "anthropic-claude"
    GoogleGemini -> "google-gemini"
    ProbeVendor -> "probe"

parseVendorId :: Text -> Maybe VendorId
parseVendorId raw =
  case T.toLower (T.strip raw) of
    "google-aimode" -> Just GoogleAiMode
    "google_aimode" -> Just GoogleAiMode
    "aimode" -> Just GoogleAiMode
    "openai-chatgpt" -> Just OpenAiChatGpt
    "openai_chatgpt" -> Just OpenAiChatGpt
    "openai" -> Just OpenAiChatGpt
    "chatgpt" -> Just OpenAiChatGpt
    "anthropic-claude" -> Just AnthropicClaude
    "anthropic_claude" -> Just AnthropicClaude
    "anthropic" -> Just AnthropicClaude
    "claude" -> Just AnthropicClaude
    "google-gemini" -> Just GoogleGemini
    "google_gemini" -> Just GoogleGemini
    "gemini" -> Just GoogleGemini
    "probe" -> Just ProbeVendor
    _ -> Nothing

data AuthStatus
  = AuthOk
  | AuthChallenge Text
  | AuthUnknown
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data CapturedWireFrame = CapturedWireFrame
  { requestIdWF :: Text
  , timestampWF :: UTCTime
  , urlWF :: Text
  , statusWF :: Int
  , mimeTypeWF :: Text
  , base64EncodedWF :: Bool
  , bodyWF :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data AccountTarget = AccountTarget
  { targetId :: Text
  , targetLabel :: Text
  , targetVendor :: VendorId
  , targetUrl :: Text
  , targetCdpHost :: Maybe Text
  , targetCdpPort :: Maybe Int
  , targetWirePattern :: Maybe Text
  , targetDomSelector :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data InterrogationReport = InterrogationReport
  { reportTargetId :: Text
  , reportVendor :: VendorId
  , reportRequestedUrl :: Text
  , reportFinalUrl :: Text
  , reportPageTitle :: Text
  , reportAuth :: AuthStatus
  , reportWireFrameCount :: Int
  , reportWireBytes :: Int
  , reportDomChars :: Int
  , reportContentSha256 :: Text
  , reportElapsedMs :: Int
  , reportCapturedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data InterrogationBundle = InterrogationBundle
  { bundleReport :: InterrogationReport
  , bundleWireFrames :: [CapturedWireFrame]
  , bundleDomHtml :: Text
  , bundleDomText :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data CdpError
  = CdpHttpError Text
  | CdpInvalidWsUrl Text
  | CdpDisconnected Text
  | CdpCommandTimeout Text Int
  | CdpProtocolError Text Int Text
  | CdpJsException Text
  | CdpUnexpectedPayload Text
  deriving stock (Eq, Show)

data SyncError
  = SyncCdpError CdpError
  | SyncAuthRequired VendorId Text
  | SyncDriverError VendorId Text
  deriving stock (Eq, Show)

renderCdpError :: CdpError -> Text
renderCdpError err =
  case err of
    CdpHttpError msg -> "CDP HTTP error: " <> msg
    CdpInvalidWsUrl url -> "Invalid CDP WebSocket URL: " <> url
    CdpDisconnected reason -> "CDP WebSocket disconnected: " <> reason
    CdpCommandTimeout method ms ->
      "CDP command timed out after " <> T.pack (show ms) <> "ms: " <> method
    CdpProtocolError method code msg ->
      "CDP protocol error on " <> method <> " (" <> T.pack (show code) <> "): " <> msg
    CdpJsException msg -> "CDP JavaScript evaluation exception: " <> msg
    CdpUnexpectedPayload msg -> "Unexpected CDP payload: " <> msg

renderSyncError :: SyncError -> Text
renderSyncError err =
  case err of
    SyncCdpError cdpErr -> renderCdpError cdpErr
    SyncAuthRequired v reason ->
      "Authentication/challenge wall on " <> vendorSlug v <> ": " <> reason
    SyncDriverError v reason ->
      "Driver error on " <> vendorSlug v <> ": " <> reason
