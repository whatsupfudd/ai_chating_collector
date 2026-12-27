{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.OpenAI.ChatGPT.Types
  ( OaiListItem (..)
  , OaiListResponse (..)
  , OaiPageInfo (..)
  , OaiAuthor (..)
  , OaiThought (..)
  , OaiContent (..)
  , OaiMessage (..)
  , OaiNode (..)
  , OaiConversationWire (..)
  , OaiFollowPage (..)
  , OaiThreadSummary (..)
  , epochToUtc
  ) where

import Control.Applicative ((<|>))
import Data.Aeson
  ( FromJSON (..)
  , Object
  , ToJSON (..)
  , Value (..)
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.!=)
  , (.=)
  )
import qualified Data.Aeson.KeyMap as Km
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import GHC.Generics (Generic)

-- | Convert a Unix epoch timestamp (seconds) to UTCTime, treating <= 0 as Nothing.
epochToUtc :: Maybe Double -> Maybe UTCTime
epochToUtc Nothing = Nothing
epochToUtc (Just secs)
  | isNaN secs || isInfinite secs || secs <= 0 = Nothing
  | otherwise = Just (posixSecondsToUTCTime (realToFrac secs))

-- | Parse either a numeric Unix epoch (seconds) or an ISO-8601 string into Double epoch seconds.
parseFlexibleEpoch :: Value -> Maybe Double
parseFlexibleEpoch val =
  case val of
    Number sc -> Just (realToFrac sc)
    String s ->
      case iso8601ParseM (T.unpack (T.strip s)) :: Maybe UTCTime of
        Just _ -> Nothing
        Nothing -> Nothing
    _ -> Nothing

parseFlexibleUtc :: Value -> Maybe UTCTime
parseFlexibleUtc val =
  case val of
    Number sc -> epochToUtc (Just (realToFrac sc))
    String s -> iso8601ParseM (T.unpack (T.strip s))
    _ -> Nothing

-- ----------------------------------------------------------------------------
-- 1. Sidebar List Endpoint: GET /backend-api/conversations
-- ----------------------------------------------------------------------------

data OaiListItem = OaiListItem
  { oliId :: Text
  , oliTitle :: Text
  , oliCreateTime :: Maybe UTCTime
  , oliUpdateTime :: Maybe UTCTime
  , oliIsArchived :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiListItem where
  parseJSON = withObject "OaiListItem" $ \o -> do
    cid <- o .: "id"
    ttl <- fromMaybe "" <$> (o .:? "title")
    mbCreateVal <- o .:? "create_time"
    mbUpdateVal <- o .:? "update_time"
    archived <- fromMaybe False <$> (o .:? "is_archived")
    pure
      OaiListItem
        { oliId = cid
        , oliTitle = ttl
        , oliCreateTime = mbCreateVal >>= parseFlexibleUtc
        , oliUpdateTime = mbUpdateVal >>= parseFlexibleUtc
        , oliIsArchived = archived
        }

data OaiListResponse = OaiListResponse
  { olrItems :: [OaiListItem]
  , olrTotal :: Maybe Int
  , olrLimit :: Maybe Int
  , olrOffset :: Maybe Int
  , olrHasMissing :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiListResponse where
  parseJSON = withObject "OaiListResponse" $ \o ->
    OaiListResponse
      <$> (fromMaybe [] <$> (o .:? "items"))
      <*> (o .:? "total")
      <*> (o .:? "limit")
      <*> (o .:? "offset")
      <*> (fromMaybe False <$> (o .:? "has_missing_conversations"))

data OaiThreadSummary = OaiThreadSummary
  { otsThreadId :: Text
  , otsUrl :: Text
  , otsTitle :: Text
  , otsCreateTime :: Maybe UTCTime
  , otsUpdateTime :: Maybe UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- ----------------------------------------------------------------------------
-- 2. Conversation Wire Formats (V1 mapping DAG & V2 paginated messages)
-- ----------------------------------------------------------------------------

data OaiPageInfo = OaiPageInfo
  { opiStartCursor :: Maybe Text
  , opiEndCursor :: Maybe Text
  , opiHasPreviousPage :: Bool
  , opiHasNextPage :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiPageInfo where
  parseJSON = withObject "OaiPageInfo" $ \o ->
    OaiPageInfo
      <$> (o .:? "start_cursor")
      <*> (o .:? "end_cursor")
      <*> (fromMaybe False <$> (o .:? "has_previous_page"))
      <*> (fromMaybe False <$> (o .:? "has_next_page"))

data OaiAuthor = OaiAuthor
  { oaRole :: Text
  , oaName :: Maybe Text
  , oaMetadata :: Value
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiAuthor where
  parseJSON = withObject "OaiAuthor" $ \o ->
    OaiAuthor
      <$> (fromMaybe "unknown" <$> (o .:? "role"))
      <*> (o .:? "name")
      <*> (fromMaybe (object []) <$> (o .:? "metadata"))

data OaiThought = OaiThought
  { othSummary :: Text
  , othContent :: Text
  , othChunks :: [Text]
  , othFinished :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiThought where
  parseJSON = withObject "OaiThought" $ \o ->
    OaiThought
      <$> (fromMaybe "" <$> (o .:? "summary"))
      <*> (fromMaybe "" <$> (o .:? "content"))
      <*> (fromMaybe [] <$> (o .:? "chunks"))
      <*> (fromMaybe True <$> (o .:? "finished"))

data OaiContent
  = OaiTextContent [Value]
  | OaiMultimodalContent [Value]
  | OaiCodeContent Text (Maybe Text) Text
  | OaiExecutionOutputContent Text
  | OaiThoughtsContent (Maybe Text) [OaiThought]
  | OaiReasoningRecapContent Text
  | OaiTetherQuoteContent Text Text Text Text (Maybe Text)
  | OaiTetherBrowseContent Text (Maybe Value) (Maybe Value) (Maybe Text)
  | OaiSystemErrorContent Text Text
  | OaiOpaqueContent Text Value
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiContent where
  parseJSON = withObject "OaiContent" $ \o -> do
    ctype <- fromMaybe "unknown" <$> (o .:? "content_type")
    case ctype of
      "text" ->
        OaiTextContent <$> (o .:? "parts" .!= [])
      "multimodal_text" ->
        OaiMultimodalContent <$> (o .:? "parts" .!= [])
      "code" ->
        OaiCodeContent
          <$> (fromMaybe "" <$> (o .:? "language"))
          <*> (o .:? "response_format_name")
          <*> (fromMaybe "" <$> (o .:? "text"))
      "execution_output" ->
        OaiExecutionOutputContent <$> (fromMaybe "" <$> (o .:? "text"))
      "thoughts" ->
        OaiThoughtsContent
          <$> (o .:? "source_analysis_msg_id")
          <*> (o .:? "thoughts" .!= [])
      "reasoning_recap" ->
        OaiReasoningRecapContent <$> (fromMaybe "" <$> (o .:? "content"))
      "tether_quote" ->
        OaiTetherQuoteContent
          <$> (fromMaybe "" <$> (o .:? "url"))
          <*> (fromMaybe "" <$> (o .:? "domain"))
          <*> (fromMaybe "" <$> (o .:? "text"))
          <*> (fromMaybe "" <$> (o .:? "title"))
          <*> (o .:? "tether_id")
      "tether_browsing_display" ->
        OaiTetherBrowseContent
          <$> (fromMaybe "" <$> (o .:? "result" <|> o .:? "results"))
          <*> (o .:? "summary")
          <*> (o .:? "assets")
          <*> (o .:? "tether_id")
      "system_error" ->
        OaiSystemErrorContent
          <$> (fromMaybe "system_error" <$> (o .:? "name"))
          <*> (fromMaybe "" <$> (o .:? "text"))
      other ->
        pure (OaiOpaqueContent other (Object o))

data OaiMessage = OaiMessage
  { omId :: Text
  , omAuthor :: OaiAuthor
  , omCreateTime :: Maybe UTCTime
  , omUpdateTime :: Maybe UTCTime
  , omContent :: OaiContent
  , omStatus :: Maybe Text
  , omEndTurn :: Maybe Bool
  , omRecipient :: Maybe Text
  , omChannel :: Maybe Text
  , omParentIdMeta :: Maybe Text
  , omMetadata :: Value
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiMessage where
  parseJSON = withObject "OaiMessage" $ \o -> do
    mid <- o .: "id"
    auth <- o .: "author"
    mbCrVal <- o .:? "create_time"
    mbUpVal <- o .:? "update_time"
    cnt <- o .: "content"
    st <- o .:? "status"
    endT <- o .:? "end_turn"
    recipTxt <- o .:? "recipient"
    chanTxt <- o .:? "channel"
    metaVal <- fromMaybe (object []) <$> (o .:? "metadata")
    let mbMetaParent =
          case metaVal of
            Object mo ->
              case Km.lookup "parent_id" mo of
                Just (String p) | not (T.null (T.strip p)) -> Just (T.strip p)
                _ -> Nothing
            _ -> Nothing
    pure
      OaiMessage
        { omId = mid
        , omAuthor = auth
        , omCreateTime = mbCrVal >>= parseFlexibleUtc
        , omUpdateTime = mbUpVal >>= parseFlexibleUtc
        , omContent = cnt
        , omStatus = st
        , omEndTurn = endT
        , omRecipient = recipTxt
        , omChannel = chanTxt
        , omParentIdMeta = mbMetaParent
        , omMetadata = metaVal
        }

data OaiNode = OaiNode
  { onId :: Text
  , onMessage :: Maybe OaiMessage
  , onParent :: Maybe Text
  , onChildren :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiNode where
  parseJSON = withObject "OaiNode" $ \o ->
    OaiNode
      <$> o .: "id"
      <*> (o .:? "message")
      <*> (o .:? "parent")
      <*> (o .:? "children" .!= [])

data OaiFollowPage = OaiFollowPage
  { ofpMessages :: [OaiMessage]
  , ofpPageInfo :: Maybe OaiPageInfo
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiFollowPage where
  parseJSON = withObject "OaiFollowPage" $ \o ->
    OaiFollowPage
      <$> (o .:? "messages" .!= [])
      <*> (o .:? "page_info")

data OaiConversationWire
  = OaiV1Wire
      { ov1ConvId :: Maybe Text
      , ov1Title :: Text
      , ov1CreateTime :: Maybe UTCTime
      , ov1UpdateTime :: Maybe UTCTime
      , ov1CurrentNode :: Maybe Text
      , ov1DefaultModel :: Maybe Text
      , ov1Mapping :: Map Text OaiNode
      }
  | OaiV2Wire
      { ov2ConvId :: Maybe Text
      , ov2Title :: Text
      , ov2CreateTime :: Maybe UTCTime
      , ov2UpdateTime :: Maybe UTCTime
      , ov2CurrentNode :: Maybe Text
      , ov2DefaultModel :: Maybe Text
      , ov2Messages :: [OaiMessage]
      , ov2PageInfo :: Maybe OaiPageInfo
      }
  deriving stock (Eq, Show, Generic)

instance FromJSON OaiConversationWire where
  parseJSON = withObject "OaiConversationWire" $ \o -> do
    mbId <- (o .:? "conversation_id") <|> (o .:? "id")
    ttl <- fromMaybe "" <$> (o .:? "title")
    mbCrVal <- o .:? "create_time"
    mbUpVal <- o .:? "update_time"
    mbCurNode <- o .:? "current_node"
    mbModel <- o .:? "default_model_slug"
    let hasMapping = Km.member "mapping" o
        hasMessages = Km.member "messages" o
    if hasMapping
      then do
        mp <- o .: "mapping"
        pure
          OaiV1Wire
            { ov1ConvId = mbId
            , ov1Title = ttl
            , ov1CreateTime = mbCrVal >>= parseFlexibleUtc
            , ov1UpdateTime = mbUpVal >>= parseFlexibleUtc
            , ov1CurrentNode = mbCurNode
            , ov1DefaultModel = mbModel
            , ov1Mapping = mp
            }
      else
        if hasMessages
          then do
            msgs <- o .: "messages"
            pInfo <- o .:? "page_info"
            pure
              OaiV2Wire
                { ov2ConvId = mbId
                , ov2Title = ttl
                , ov2CreateTime = mbCrVal >>= parseFlexibleUtc
                , ov2UpdateTime = mbUpVal >>= parseFlexibleUtc
                , ov2CurrentNode = mbCurNode
                , ov2DefaultModel = mbModel
                , ov2Messages = msgs
                , ov2PageInfo = pInfo
                }
          else fail "Expected OpenAI conversation JSON with either 'mapping' (V1) or 'messages' (V2)"

-- Silence unused helper if only parseFlexibleUtc is needed externally
_unusedEpoch :: Value -> Maybe Double
_unusedEpoch = parseFlexibleEpoch
