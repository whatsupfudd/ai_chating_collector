{-# LANGUAGE RecordWildCards #-}

module Collector.Vendors.OpenAI.ChatGPT.Linearizer
  ( linearizeOaiConversation
  , convertOaiContentToBlocks
  , walkActiveV1Branch
  , walkActiveV2Branch
  ) where

import Collector.Core.Model
  ( BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , MessageRole (..)
  , mkMarkdownBlock
  , parseMessageRole
  )
import Collector.Core.Types (VendorId (..))
import Collector.Vendors.OpenAI.ChatGPT.Types
  ( OaiAuthor (..)
  , OaiContent (..)
  , OaiConversationWire (..)
  , OaiMessage (..)
  , OaiNode (..)
  , OaiThought (..)
  )
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as Km
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Linearize an OpenAI V1 or V2 wire conversation into Collector's unified
-- non-alternating 'CanonicalConversation'.
linearizeOaiConversation ::
  Text -> -- fallback threadId (from URL or list item)
  Text -> -- source_url
  OaiConversationWire ->
  CanonicalConversation
linearizeOaiConversation fallbackThreadId sourceUrl wire =
  case wire of
    OaiV1Wire {..} ->
      let tid = fromMaybe fallbackThreadId ov1ConvId
          activeNodes = walkActiveV1Branch ov1CurrentNode ov1Mapping
          msgs = mapMaybe (nodeToCanonicalMessage ov1DefaultModel) activeNodes
          ttl = deriveTitle ov1Title tid msgs
       in CanonicalConversation
            { ccVendor = OpenAiChatGpt
            , ccVendorThreadId = tid
            , ccSourceUrl = sourceUrl
            , ccTitle = ttl
            , ccRemoteCreatedAt = ov1CreateTime
            , ccRemoteUpdatedAt = ov1UpdateTime
            , ccActiveLeafVendorId = ov1CurrentNode
            , ccMessages = msgs
            , ccConversationMeta =
                object
                  [ "wire_format" .= ("v1-mapping" :: Text)
                  , "default_model_slug" .= ov1DefaultModel
                  , "total_dag_nodes" .= Map.size ov1Mapping
                  ]
            }
    OaiV2Wire {..} ->
      let tid = fromMaybe fallbackThreadId ov2ConvId
          activeMsgs = walkActiveV2Branch ov2CurrentNode ov2Messages
          msgs = mapMaybe (v2MsgToCanonicalMessage ov2DefaultModel) activeMsgs
          ttl = deriveTitle ov2Title tid msgs
       in CanonicalConversation
            { ccVendor = OpenAiChatGpt
            , ccVendorThreadId = tid
            , ccSourceUrl = sourceUrl
            , ccTitle = ttl
            , ccRemoteCreatedAt = ov2CreateTime
            , ccRemoteUpdatedAt = ov2UpdateTime
            , ccActiveLeafVendorId = ov2CurrentNode
            , ccMessages = msgs
            , ccConversationMeta =
                object
                  [ "wire_format" .= ("v2-messages" :: Text)
                  , "default_model_slug" .= ov2DefaultModel
                  , "raw_message_count" .= length ov2Messages
                  ]
            }

deriveTitle :: Text -> Text -> [CanonicalMessage] -> Text
deriveTitle rawTitle fallbackTid msgs
  | not (T.null (T.strip rawTitle)) = T.strip rawTitle
  | otherwise =
      case [T.take 120 (T.strip b.cbBodyText) | m <- msgs, m.cmRole == RoleUser, b <- m.cmBlocks, not (T.null (T.strip b.cbBodyText))] of
        (firstPrompt : _) -> firstPrompt
        [] -> fallbackTid

-- | Walk backward from @current_node@ via @parent@ links to the root, guarding
-- against cycles, then reverse to chronological root-to-leaf order.
-- Falls back to chronological timestamp ordering if @current_node@ is missing.
walkActiveV1Branch :: Maybe Text -> Map Text OaiNode -> [OaiNode]
walkActiveV1Branch mbLeaf nodeMap =
  case mbLeaf >>= (`Map.lookup` nodeMap) of
    Just leafNode -> reverse (go Set.empty leafNode)
    Nothing ->
      -- Fallback: find deepest/latest leaf node with no children
      let leaves = [n | n <- Map.elems nodeMap, null n.onChildren]
          orderedLeaves = sortOn (\n -> n.onMessage >>= (.omCreateTime)) leaves
       in case reverse orderedLeaves of
            (bestLeaf : _) -> reverse (go Set.empty bestLeaf)
            [] -> sortOn (\n -> n.onMessage >>= (.omCreateTime)) (Map.elems nodeMap)
  where
    go :: Set Text -> OaiNode -> [OaiNode]
    go seen node
      | Set.member node.onId seen = []
      | otherwise =
          let seen' = Set.insert node.onId seen
           in case node.onParent >>= (`Map.lookup` nodeMap) of
                Nothing -> [node]
                Just parentNode -> node : go seen' parentNode

-- | Linearize V2 flat messages by walking backward from @current_node@ through
-- @metadata.parent_id@ links. If parent links are absent, falls back to
-- chronological creation order while preserving input order as tie-breaker.
walkActiveV2Branch :: Maybe Text -> [OaiMessage] -> [OaiMessage]
walkActiveV2Branch mbLeaf msgs =
  let byId = Map.fromList [(m.omId, m) | m <- msgs]
   in case mbLeaf >>= (`Map.lookup` byId) of
        Just leafMsg
          | any (\m -> m.omParentIdMeta /= Nothing) msgs ->
              reverse (go byId Set.empty leafMsg)
        _ ->
          map snd (sortOn (\(idx, m) -> (m.omCreateTime, idx)) (zip [0 :: Int ..] msgs))
  where
    go :: Map Text OaiMessage -> Set Text -> OaiMessage -> [OaiMessage]
    go byId seen msg
      | Set.member msg.omId seen = []
      | otherwise =
          let seen' = Set.insert msg.omId seen
           in case msg.omParentIdMeta >>= (`Map.lookup` byId) of
                Nothing -> [msg]
                Just parentMsg -> msg : go byId seen' parentMsg

nodeToCanonicalMessage :: Maybe Text -> OaiNode -> Maybe CanonicalMessage
nodeToCanonicalMessage mbModel node = do
  msg <- node.onMessage
  oaiMessageToCanonical mbModel node.onParent msg

v2MsgToCanonicalMessage :: Maybe Text -> OaiMessage -> Maybe CanonicalMessage
v2MsgToCanonicalMessage mbModel msg =
  oaiMessageToCanonical mbModel msg.omParentIdMeta msg

oaiMessageToCanonical :: Maybe Text -> Maybe Text -> OaiMessage -> Maybe CanonicalMessage
oaiMessageToCanonical mbModel mbParentId msg =
  let blocks = convertOaiContentToBlocks msg.omContent
      role = fromMaybe RoleUnknown (parseMessageRole msg.omAuthor.oaRole)
      isHiddenSystem =
        role == RoleSystem
          && isEmptyBlocks blocks
          && isVisuallyHidden msg.omMetadata
      isCompleteFlag =
        case msg.omStatus of
          Just st | T.toLower (T.strip st) == "in_progress" -> False
          _ -> True
   in if isHiddenSystem || null blocks
        then Nothing
        else
          Just
            CanonicalMessage
              { cmVendorMsgId = Just msg.omId
              , cmVendorParentId = mbParentId
              , cmRole = role
              , cmAuthorName = msg.omAuthor.oaName
              , cmRemoteCreatedAt = msg.omCreateTime
              , cmRemoteUpdatedAt = msg.omUpdateTime
              , cmIsComplete = isCompleteFlag
              , cmBlocks = blocks
              , cmVendorMeta =
                  object
                    [ "status" .= msg.omStatus
                    , "end_turn" .= msg.omEndTurn
                    , "recipient" .= msg.omRecipient
                    , "channel" .= msg.omChannel
                    , "model_slug" .= mbModel
                    , "raw_metadata" .= msg.omMetadata
                    ]
              }
  where
    isEmptyBlocks :: [CanonicalBlock] -> Bool
    isEmptyBlocks = all (\b -> T.null (T.strip b.cbBodyText) && b.cbStructuredPayload == object [])

    isVisuallyHidden :: Value -> Bool
    isVisuallyHidden (Object mo) =
      case Km.lookup "is_visually_hidden_from_conversation" mo of
        Just (Bool True) -> True
        _ -> False
    isVisuallyHidden _ = False

-- | Map every OpenAI message content variant into ordered Collector 'CanonicalBlock's.
convertOaiContentToBlocks :: OaiContent -> [CanonicalBlock]
convertOaiContentToBlocks content =
  case content of
    OaiTextContent parts ->
      let textChunks = [t | String t <- parts, not (T.null (T.strip t))]
          extraParts = [v | v <- parts, not (isJsonString v)]
          mdBlocks =
            if null textChunks
              then []
              else [mkMarkdownBlock (T.intercalate "\n\n" textChunks)]
          extraBlocks = map multimodalPartToBlock extraParts
       in mdBlocks <> extraBlocks

    OaiMultimodalContent parts ->
      mapMaybe multimodalPartToMaybeBlock parts

    OaiCodeContent lang mbFmt codeTxt
      | T.null (T.strip codeTxt) -> []
      | otherwise ->
          [ CanonicalBlock
              { cbKind = BlockCode
              , cbLanguage = if T.null (T.strip lang) then Nothing else Just (T.strip lang)
              , cbTitle = mbFmt
              , cbBodyText = codeTxt
              , cbStructuredPayload = object ["response_format_name" .= mbFmt]
              }
          ]

    OaiExecutionOutputContent outTxt
      | T.null (T.strip outTxt) -> []
      | otherwise ->
          [ CanonicalBlock
              { cbKind = BlockToolResult
              , cbLanguage = Nothing
              , cbTitle = Just "execution_output"
              , cbBodyText = outTxt
              , cbStructuredPayload = object []
              }
          ]

    OaiThoughtsContent mbSourceId thoughts ->
      [ CanonicalBlock
          { cbKind = BlockThinking
          , cbLanguage = Nothing
          , cbTitle =
              if T.null (T.strip th.othSummary)
                then Just "Thinking"
                else Just (T.strip th.othSummary)
          , cbBodyText =
              if not (T.null (T.strip th.othContent))
                then th.othContent
                else T.intercalate "\n" th.othChunks
          , cbStructuredPayload =
              object
                [ "finished" .= th.othFinished
                , "source_analysis_msg_id" .= mbSourceId
                ]
          }
      | th <- thoughts
      , not (T.null (T.strip th.othContent) && null th.othChunks && T.null (T.strip th.othSummary))
      ]

    OaiReasoningRecapContent recapTxt
      | T.null (T.strip recapTxt) -> []
      | otherwise ->
          [ CanonicalBlock
              { cbKind = BlockThinking
              , cbLanguage = Nothing
              , cbTitle = Just "Reasoning Recap"
              , cbBodyText = recapTxt
              , cbStructuredPayload = object ["kind" .= ("reasoning_recap" :: Text)]
              }
          ]

    OaiTetherQuoteContent url domain txt title mbTetherId ->
      let label = if T.null (T.strip title) then domain else T.strip title
          bodyLine =
            if T.null (T.strip url)
              then txt
              else "- [" <> label <> "](" <> url <> "): " <> txt
       in [ CanonicalBlock
              { cbKind = BlockSources
              , cbLanguage = Nothing
              , cbTitle = Just label
              , cbBodyText = bodyLine
              , cbStructuredPayload =
                  object
                    [ "url" .= url
                    , "domain" .= domain
                    , "title" .= title
                    , "tether_id" .= mbTetherId
                    ]
              }
          ]

    OaiTetherBrowseContent resTxt mbSummary mbAssets mbTetherId ->
      [ CanonicalBlock
          { cbKind = BlockSources
          , cbLanguage = Nothing
          , cbTitle = Just "Web Browsing Results"
          , cbBodyText = resTxt
          , cbStructuredPayload =
              object
                [ "summary" .= mbSummary
                , "assets" .= mbAssets
                , "tether_id" .= mbTetherId
                ]
          }
      ]

    OaiSystemErrorContent errName errTxt ->
      [ CanonicalBlock
          { cbKind = BlockSystemError
          , cbLanguage = Nothing
          , cbTitle = Just errName
          , cbBodyText = errTxt
          , cbStructuredPayload = object ["name" .= errName]
          }
      ]

    OaiOpaqueContent ctype rawVal ->
      [ CanonicalBlock
          { cbKind = BlockOpaque
          , cbLanguage = Nothing
          , cbTitle = Just ctype
          , cbBodyText = ""
          , cbStructuredPayload = rawVal
          }
      ]
  where
    isJsonString (String _) = True
    isJsonString _ = False

multimodalPartToMaybeBlock :: Value -> Maybe CanonicalBlock
multimodalPartToMaybeBlock val =
  case val of
    String s
      | T.null (T.strip s) -> Nothing
      | otherwise -> Just (mkMarkdownBlock s)
    Null -> Nothing
    other -> Just (multimodalPartToBlock other)

multimodalPartToBlock :: Value -> CanonicalBlock
multimodalPartToBlock val =
  case val of
    Object o ->
      let ctype =
            case Km.lookup "content_type" o of
              Just (String t) -> t
              _ -> "multimodal_part"
          mbText =
            case Km.lookup "text" o of
              Just (String t) | not (T.null (T.strip t)) -> Just t
              _ -> Nothing
          mbAssetPtr =
            case Km.lookup "asset_pointer" o of
              Just (String p) -> Just p
              _ -> Nothing
       in if ctype == "audio_transcription"
            then
              CanonicalBlock
                { cbKind = BlockMarkdown
                , cbLanguage = Nothing
                , cbTitle = Just "Audio Transcription"
                , cbBodyText = fromMaybe "" mbText
                , cbStructuredPayload = val
                }
            else
              CanonicalBlock
                { cbKind = BlockMediaPointer
                , cbLanguage = Nothing
                , cbTitle = Just ctype
                , cbBodyText = fromMaybe (fromMaybe "" mbAssetPtr) mbText
                , cbStructuredPayload = val
                }
    other ->
      CanonicalBlock
        { cbKind = BlockOpaque
        , cbLanguage = Nothing
        , cbTitle = Just "multimodal_part"
        , cbBodyText = ""
        , cbStructuredPayload = toJSON other
        }
