{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.Anthropic.Claude.Types
  ( ClaudeOrg (..)
  , ClaudeListItem (..)
  , ClaudeThreadSummary (..)
  , ClaudeAttachment (..)
  , ClaudeContentBlock (..)
  , ClaudeMessageWire (..)
  , ClaudeConversationWire (..)
  , claudeSentinelRootUuid
  , isSentinelRootUuid
  ) where

import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value (..)
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.!=)
  )
import qualified Data.Aeson.KeyMap as Km
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import GHC.Generics (Generic)

claudeSentinelRootUuid :: Text
claudeSentinelRootUuid = "00000000-0000-4000-8000-000000000000"

isSentinelRootUuid :: Text -> Bool
isSentinelRootUuid raw =
  let s = T.toLower (T.strip raw)
   in T.null s
        || s == claudeSentinelRootUuid
        || s == "00000000-0000-0000-0000-000000000000"

parseIsoOpt :: Maybe Text -> Maybe UTCTime
parseIsoOpt Nothing = Nothing
parseIsoOpt (Just raw)
  | T.null (T.strip raw) = Nothing
  | otherwise = iso8601ParseM (T.unpack (T.strip raw))

-- ----------------------------------------------------------------------------
-- 1. Organization & Sidebar List Endpoints
-- ----------------------------------------------------------------------------

data ClaudeOrg = ClaudeOrg
  { coUuid :: Text
  , coName :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ClaudeOrg where
  parseJSON = withObject "ClaudeOrg" $ \o ->
    ClaudeOrg
      <$> o .: "uuid"
      <*> (fromMaybe "" <$> (o .:? "name"))

data ClaudeListItem = ClaudeListItem
  { cliUuid :: Text
  , cliName :: Text
  , cliCreatedAt :: Maybe UTCTime
  , cliUpdatedAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ClaudeListItem where
  parseJSON = withObject "ClaudeListItem" $ \o -> do
    u <- o .: "uuid"
    nm <- fromMaybe "" <$> (o .:? "name")
    cr <- o .:? "created_at"
    up <- o .:? "updated_at"
    pure
      ClaudeListItem
        { cliUuid = u
        , cliName = nm
        , cliCreatedAt = parseIsoOpt cr
        , cliUpdatedAt = parseIsoOpt up
        }

data ClaudeThreadSummary = ClaudeThreadSummary
  { ctsThreadId :: Text
  , ctsOrgId :: Maybe Text
  , ctsUrl :: Text
  , ctsTitle :: Text
  , ctsCreatedAt :: Maybe UTCTime
  , ctsUpdatedAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- ----------------------------------------------------------------------------
-- 2. Conversation Tree & Structured Content Blocks
-- ----------------------------------------------------------------------------

data ClaudeAttachment = ClaudeAttachment
  { caFileName :: Text
  , caFileType :: Maybe Text
  , caFileSize :: Maybe Int
  , caExtractedContent :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ClaudeAttachment where
  parseJSON = withObject "ClaudeAttachment" $ \o ->
    ClaudeAttachment
      <$> (fromMaybe "attachment" <$> (o .:? "file_name"))
      <*> (o .:? "file_type")
      <*> (o .:? "file_size")
      <*> (o .:? "extracted_content")

data ClaudeContentBlock
  = ClaudeTextBlock Text
  | ClaudeThinkingBlock (Maybe Text) Text
  | ClaudeToolUseBlock Text (Maybe Text) Value
  | ClaudeToolResultBlock (Maybe Text) Text Bool Value
  | ClaudeOpaqueBlock Text Value
  deriving stock (Eq, Show, Generic)

instance FromJSON ClaudeContentBlock where
  parseJSON = withObject "ClaudeContentBlock" $ \o -> do
    bType <- fromMaybe "unknown" <$> (o .:? "type")
    case bType of
      "text" ->
        ClaudeTextBlock <$> (fromMaybe "" <$> (o .:? "text"))
      "thinking" -> do
        mbSummary <- o .:? "summary"
        mbThinking <- o .:? "thinking"
        mbText <- o .:? "text"
        let body = fromMaybe "" (firstJust mbThinking mbText)
        pure (ClaudeThinkingBlock mbSummary body)
      "tool_use" ->
        ClaudeToolUseBlock
          <$> (fromMaybe "tool" <$> (o .:? "name"))
          <*> (o .:? "id")
          <*> (fromMaybe (object []) <$> (o .:? "input"))
      "tool_result" -> do
        mbName <- o .:? "name"
        isErr <- fromMaybe False <$> (o .:? "is_error")
        mbContentVal <- o .:? "content"
        let bodyTxt = extractToolResultText mbContentVal
        pure (ClaudeToolResultBlock mbName bodyTxt isErr (Object o))
      other ->
        pure (ClaudeOpaqueBlock other (Object o))
    where
      firstJust (Just x) _ = Just x
      firstJust Nothing y = y

extractToolResultText :: Maybe Value -> Text
extractToolResultText Nothing = ""
extractToolResultText (Just (String s)) = s
extractToolResultText (Just (Array arr)) =
  T.intercalate "\n" (filter (not . T.null) [extractToolResultText (Just v) | v <- foldr (:) [] arr])
extractToolResultText (Just (Object o)) =
  case Km.lookup "text" o of
    Just (String t) -> t
    _ -> ""
extractToolResultText aVal = "Error: Unexpected value in extractToolResultText (" <> (T.pack . show) aVal <> ")"


data ClaudeMessageWire = ClaudeMessageWire
  { cmwUuid :: Text
  , cmwParentUuid :: Maybe Text
  , cmwSender :: Text -- "human" | "assistant"
  , cmwText :: Text
  , cmwContent :: [ClaudeContentBlock]
  , cmwAttachments :: [ClaudeAttachment]
  , cmwFiles :: [Value]
  , cmwCreatedAt :: Maybe UTCTime
  , cmwUpdatedAt :: Maybe UTCTime
  , cmwIndex :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ClaudeMessageWire where
  parseJSON = withObject "ClaudeMessageWire" $ \o -> do
    u <- o .: "uuid"
    mbRawParent <- o .:? "parent_message_uuid"
    let cleanParent =
          case mbRawParent of
            Just p | not (isSentinelRootUuid p) -> Just (T.strip p)
            _ -> Nothing
    sndr <- fromMaybe "unknown" <$> (o .:? "sender")
    txt <- fromMaybe "" <$> (o .:? "text")
    cnt <- o .:? "content" .!= []
    atts <- o .:? "attachments" .!= []
    fls <- o .:? "files" .!= []
    cr <- o .:? "created_at"
    up <- o .:? "updated_at"
    idx <- o .:? "index"
    pure
      ClaudeMessageWire
        { cmwUuid = u
        , cmwParentUuid = cleanParent
        , cmwSender = sndr
        , cmwText = txt
        , cmwContent = cnt
        , cmwAttachments = atts
        , cmwFiles = fls
        , cmwCreatedAt = parseIsoOpt cr
        , cmwUpdatedAt = parseIsoOpt up
        , cmwIndex = idx
        }

data ClaudeConversationWire = ClaudeConversationWire
  { ccwUuid :: Text
  , ccwName :: Text
  , ccwCreatedAt :: Maybe UTCTime
  , ccwUpdatedAt :: Maybe UTCTime
  , ccwCurrentLeafUuid :: Maybe Text
  , ccwMessages :: [ClaudeMessageWire]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ClaudeConversationWire where
  parseJSON = withObject "ClaudeConversationWire" $ \o -> do
    u <- o .: "uuid"
    nm <- fromMaybe "" <$> (o .:? "name")
    cr <- o .:? "created_at"
    up <- o .:? "updated_at"
    leaf <- o .:? "current_leaf_message_uuid"
    msgs <- o .:? "chat_messages" .!= []
    pure
      ClaudeConversationWire
        { ccwUuid = u
        , ccwName = nm
        , ccwCreatedAt = parseIsoOpt cr
        , ccwUpdatedAt = parseIsoOpt up
        , ccwCurrentLeafUuid = leaf
        , ccwMessages = msgs
        }
