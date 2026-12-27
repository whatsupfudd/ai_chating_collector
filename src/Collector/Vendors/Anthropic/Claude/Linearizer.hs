{-# LANGUAGE RecordWildCards #-}

module Collector.Vendors.Anthropic.Claude.Linearizer
  ( linearizeClaudeConversation
  , walkActiveClaudeBranch
  , convertClaudeMessageToBlocks
  , extractAntArtifacts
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
import Collector.Vendors.Anthropic.Claude.Types
  ( ClaudeAttachment (..)
  , ClaudeContentBlock (..)
  , ClaudeConversationWire (..)
  , ClaudeMessageWire (..)
  )
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Ak
import qualified Data.Aeson.KeyMap as Km
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Linearize a Claude conversation tree into Collector's unified
-- non-alternating 'CanonicalConversation'.
linearizeClaudeConversation ::
  Text -> -- source_url
  ClaudeConversationWire ->
  CanonicalConversation
linearizeClaudeConversation sourceUrl ClaudeConversationWire {..} =
  let activeMsgs = walkActiveClaudeBranch ccwCurrentLeafUuid ccwMessages
      canonicalMsgs = mapMaybe toCanonicalMessage activeMsgs
      ttl = deriveTitle ccwName ccwUuid canonicalMsgs
   in CanonicalConversation
        { ccVendor = AnthropicClaude
        , ccVendorThreadId = ccwUuid
        , ccSourceUrl = sourceUrl
        , ccTitle = ttl
        , ccRemoteCreatedAt = ccwCreatedAt
        , ccRemoteUpdatedAt = ccwUpdatedAt
        , ccActiveLeafVendorId = ccwCurrentLeafUuid
        , ccMessages = canonicalMsgs
        , ccConversationMeta =
            object
              [ "wire_format" .= ("claude-chat-messages" :: Text)
              , "total_tree_messages" .= length ccwMessages
              ]
        }

deriveTitle :: Text -> Text -> [CanonicalMessage] -> Text
deriveTitle rawName fallbackUuid msgs
  | not (T.null (T.strip rawName)) = T.strip rawName
  | otherwise =
      case [T.take 120 (T.strip b.cbBodyText) | m <- msgs, m.cmRole == RoleUser, b <- m.cmBlocks, not (T.null (T.strip b.cbBodyText))] of
        (firstPrompt : _) -> firstPrompt
        [] -> fallbackUuid

-- | Walk backward from @current_leaf_message_uuid@ through @parent_message_uuid@
-- links (guarding against cycles) and reverse to root-to-leaf order.
-- Falls back to chronological @(created_at, index)@ ordering if leaf or parent
-- links are absent (e.g., flat privacy export archives).
walkActiveClaudeBranch :: Maybe Text -> [ClaudeMessageWire] -> [ClaudeMessageWire]
walkActiveClaudeBranch mbLeaf msgs =
  let byId = Map.fromList [(m.cmwUuid, m) | m <- msgs]
      hasParentLinks = any (\m -> m.cmwParentUuid /= Nothing) msgs
   in case mbLeaf >>= (`Map.lookup` byId) of
        Just leafMsg
          | hasParentLinks || length msgs == 1 ->
              reverse (go byId Set.empty leafMsg)
        _ ->
          map snd (sortOn (\(i, m) -> (m.cmwCreatedAt, m.cmwIndex, i)) (zip [0 :: Int ..] msgs))
  where
    go :: Map Text ClaudeMessageWire -> Set Text -> ClaudeMessageWire -> [ClaudeMessageWire]
    go byId seen msg
      | Set.member msg.cmwUuid seen = []
      | otherwise =
          let seen' = Set.insert msg.cmwUuid seen
           in case msg.cmwParentUuid >>= (`Map.lookup` byId) of
                Nothing -> [msg]
                Just parentMsg -> msg : go byId seen' parentMsg

toCanonicalMessage :: ClaudeMessageWire -> Maybe CanonicalMessage
toCanonicalMessage msg =
  let blocks = convertClaudeMessageToBlocks msg
      role = fromMaybe RoleUnknown (parseMessageRole msg.cmwSender)
   in if null blocks
        then Nothing
        else
          Just
            CanonicalMessage
              { cmVendorMsgId = Just msg.cmwUuid
              , cmVendorParentId = msg.cmwParentUuid
              , cmRole = role
              , cmAuthorName =
                  if role == RoleAssistant then Just "anthropic-claude" else Nothing
              , cmRemoteCreatedAt = msg.cmwCreatedAt
              , cmRemoteUpdatedAt = msg.cmwUpdatedAt
              , cmIsComplete = True
              , cmBlocks = blocks
              , cmVendorMeta =
                  object
                    [ "sender" .= msg.cmwSender
                    , "index" .= msg.cmwIndex
                    , "attachment_count" .= length msg.cmwAttachments
                    , "file_count" .= length msg.cmwFiles
                    ]
              }

-- | Convert a Claude message's structured @content[]@ array (or legacy @text@
-- field with inline @<antArtifact>@ XML tags) plus attachments and files into
-- ordered Collector 'CanonicalBlock's.
convertClaudeMessageToBlocks :: ClaudeMessageWire -> [CanonicalBlock]
convertClaudeMessageToBlocks msg =
  let contentBlocks =
        if not (null msg.cmwContent)
          then concatMap convertContentBlock msg.cmwContent
          else
            if T.null (T.strip msg.cmwText)
              then []
              else extractAntArtifacts msg.cmwText
      attachmentBlocks = map attachmentToBlock msg.cmwAttachments
      fileBlocks = map fileToBlock msg.cmwFiles
   in contentBlocks <> attachmentBlocks <> fileBlocks

convertContentBlock :: ClaudeContentBlock -> [CanonicalBlock]
convertContentBlock blk =
  case blk of
    ClaudeTextBlock txt
      | T.null (T.strip txt) -> []
      | otherwise -> extractAntArtifacts txt

    ClaudeThinkingBlock mbSummary thinkingTxt
      | T.null (T.strip thinkingTxt) -> []
      | otherwise ->
          [ CanonicalBlock
              { cbKind = BlockThinking
              , cbLanguage = Nothing
              , cbTitle =
                  case mbSummary of
                    Just s | not (T.null (T.strip s)) -> Just (T.strip s)
                    _ -> Just "Thinking"
              , cbBodyText = T.strip thinkingTxt
              , cbStructuredPayload = object ["summary" .= mbSummary]
              }
          ]

    ClaudeToolUseBlock toolName mbToolId inputVal
      | T.toLower (T.strip toolName) == "artifacts" ->
          [artifactToolToBlock mbToolId inputVal]
      | otherwise ->
          [ CanonicalBlock
              { cbKind = BlockToolCall
              , cbLanguage = Nothing
              , cbTitle = Just toolName
              , cbBodyText = ""
              , cbStructuredPayload =
                  object
                    [ "tool_name" .= toolName
                    , "tool_use_id" .= mbToolId
                    , "input" .= inputVal
                    ]
              }
          ]

    ClaudeToolResultBlock mbName bodyTxt isErr rawVal ->
      [ CanonicalBlock
          { cbKind = if isErr then BlockSystemError else BlockToolResult
          , cbLanguage = Nothing
          , cbTitle = Just (fromMaybe "tool_result" mbName)
          , cbBodyText = bodyTxt
          , cbStructuredPayload = rawVal
          }
      ]

    ClaudeOpaqueBlock bType rawVal ->
      [ CanonicalBlock
          { cbKind = BlockOpaque
          , cbLanguage = Nothing
          , cbTitle = Just bType
          , cbBodyText = ""
          , cbStructuredPayload = rawVal
          }
      ]

artifactToolToBlock :: Maybe Text -> Value -> CanonicalBlock
artifactToolToBlock mbToolId inputVal =
  let mbTitle = lookupStr "title" inputVal
      mbLang = lookupStr "language" inputVal
      mbId = lookupStr "id" inputVal
      mbType = lookupStr "type" inputVal
      mbCmd = lookupStr "command" inputVal
      bodyTxt = fromMaybe "" (lookupStr "content" inputVal)
   in CanonicalBlock
        { cbKind = BlockArtifact
        , cbLanguage = mbLang
        , cbTitle = Just (fromMaybe (fromMaybe "Artifact" mbId) mbTitle)
        , cbBodyText = bodyTxt
        , cbStructuredPayload =
            object
              [ "identifier" .= mbId
              , "artifact_type" .= mbType
              , "command" .= mbCmd
              , "tool_use_id" .= mbToolId
              ]
        }

lookupStr :: Text -> Value -> Maybe Text
lookupStr key (Object o) =
  case Km.lookup (Ak.fromText key) o of
    Just (String s) | not (T.null (T.strip s)) -> Just (T.strip s)
    _ -> Nothing
lookupStr _ _ = Nothing

attachmentToBlock :: ClaudeAttachment -> CanonicalBlock
attachmentToBlock att =
  CanonicalBlock
    { cbKind = BlockMediaPointer
    , cbLanguage = Nothing
    , cbTitle = Just att.caFileName
    , cbBodyText = fromMaybe "" att.caExtractedContent
    , cbStructuredPayload =
        object
          [ "file_name" .= att.caFileName
          , "file_type" .= att.caFileType
          , "file_size" .= att.caFileSize
          ]
    }

fileToBlock :: Value -> CanonicalBlock
fileToBlock fileVal =
  CanonicalBlock
    { cbKind = BlockMediaPointer
    , cbLanguage = Nothing
    , cbTitle = lookupStr "file_name" fileVal
    , cbBodyText = ""
    , cbStructuredPayload = toJSON fileVal
    }

-- | Split inline @<antArtifact ...>...</antArtifact>@ tags out of prose text
-- into alternating 'BlockMarkdown' and 'BlockArtifact' blocks.
extractAntArtifacts :: Text -> [CanonicalBlock]
extractAntArtifacts = go
  where
    openTag = "<antArtifact"
    closeTag = "</antArtifact>"

    go txt =
      let (before, rest) = T.breakOn openTag txt
       in if T.null rest
            then [mkMarkdownBlock (T.strip before) | not (T.null (T.strip before))]
            else
              let beforeBlocks = [mkMarkdownBlock (T.strip before) | not (T.null (T.strip before))]
                  afterOpen = T.drop (T.length openTag) rest
                  (attrPart, afterGt) = T.breakOn ">" afterOpen
               in case T.stripPrefix ">" afterGt of
                    Nothing ->
                      [mkMarkdownBlock (T.strip txt) | not (T.null (T.strip txt))]
                    Just bodyAndRest ->
                      let (artBody, tailPart) = T.breakOn closeTag bodyAndRest
                          remTxt =
                            case T.stripPrefix closeTag tailPart of
                              Just afterClose -> afterClose
                              Nothing -> ""
                          attrs = parseXmlAttrs attrPart
                          artBlock =
                            CanonicalBlock
                              { cbKind = BlockArtifact
                              , cbLanguage = lookup "language" attrs
                              , cbTitle =
                                  case lookup "title" attrs of
                                    Just t | not (T.null (T.strip t)) -> Just (T.strip t)
                                    _ -> Just (fromMaybe "Artifact" (lookup "identifier" attrs))
                              , cbBodyText = T.strip artBody
                              , cbStructuredPayload =
                                  object
                                    [ "identifier" .= lookup "identifier" attrs
                                    , "artifact_type" .= lookup "type" attrs
                                    ]
                              }
                       in beforeBlocks <> [artBlock] <> go remTxt

parseXmlAttrs :: Text -> [(Text, Text)]
parseXmlAttrs = go . T.stripStart
  where
    go s
      | T.null s = []
      | otherwise =
          let (k, rest1) = T.breakOn "=" s
              key = T.toLower (T.strip k)
           in case T.stripPrefix "=" rest1 of
                Nothing -> []
                Just rest2 ->
                  let trimmed = T.stripStart rest2
                   in case T.uncons trimmed of
                        Just (q, afterQ) | q == '"' || q == '\'' ->
                          let (val, afterVal) = T.breakOn (T.singleton q) afterQ
                              next = T.stripStart (T.drop 1 afterVal)
                           in (key, val) : go next
                        _ -> []
