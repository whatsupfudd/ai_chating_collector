{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.Google.AiMode.Types
  ( AiModeCaptureFrame (..)
  , AiModeSidebarThread (..)
  , AiModeSourceCard (..)
  , AiModeCapturedTurn (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:?), (.=))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import qualified Data.Text as T
import GHC.Generics (Generic)

-- | Wire/DOM capture frame schema compatible with single/src/Logic/Ingest.hs
-- so historical .ndjson captures and live CDP captures share one decoder.
data AiModeCaptureFrame = AiModeCaptureFrame
  { amfSessionId :: Text
  , amfTs :: Text
  , amfKind :: Text -- "wire" | "dom_snapshot"
  , amfUrl :: Maybe Text
  , amfBody :: Maybe Text
  , amfStatus :: Maybe Int
  , amfMimeType :: Maybe Text
  , amfBase64Encoded :: Maybe Bool
  , amfError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AiModeCaptureFrame where
  parseJSON = withObject "AiModeCaptureFrame" $ \v -> do
    mSid <- v .:? "sessionId"
    mTs <- v .:? "ts"
    mKind <- v .:? "kind"
    mUrl <- v .:? "url"
    mBody <- v .:? "body"
    mStatus <- v .:? "status"
    mMime <- v .:? "mimeType"
    mB64 <- v .:? "base64Encoded"
    mErr <- v .:? "error"
    let cleanSid =
          case mSid of
            Just s | not (T.null (T.strip s)) -> T.strip s
            _ -> "unassigned-session"
    pure
      AiModeCaptureFrame
        { amfSessionId = cleanSid
        , amfTs = fromMaybe "" mTs
        , amfKind = fromMaybe "wire" mKind
        , amfUrl = mUrl
        , amfBody = mBody
        , amfStatus = mStatus
        , amfMimeType = mMime
        , amfBase64Encoded = mB64
        , amfError = mErr
        }

instance ToJSON AiModeCaptureFrame where
  toJSON f =
    object
      [ "sessionId" .= f.amfSessionId
      , "ts" .= f.amfTs
      , "kind" .= f.amfKind
      , "url" .= f.amfUrl
      , "body" .= f.amfBody
      , "status" .= f.amfStatus
      , "mimeType" .= f.amfMimeType
      , "base64Encoded" .= f.amfBase64Encoded
      , "error" .= f.amfError
      ]

data AiModeSidebarThread = AiModeSidebarThread
  { amstThreadId :: Text
  , amstUrl :: Text
  , amstTitle :: Text
  , amstRank :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data AiModeSourceCard = AiModeSourceCard
  { amscTitle :: Text
  , amscUrl :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data AiModeCapturedTurn = AiModeCapturedTurn
  { amctId :: Maybe Text
  , amctTimestamp :: Text
  , amctRemoteTime :: Maybe UTCTime
  , amctUser :: Maybe Text
  , amctAssistantBody :: Maybe Text
  , amctSources :: [AiModeSourceCard]
  }
  deriving stock (Eq, Show)
