{-# LANGUAGE FlexibleContexts #-}
module Collector.Vendors.OpenAI.ChatGPT.WireParser
  ( parseOaiListBytes
  , parseOaiConversationBytes
  , parseOaiFollowBytes
  , parseOaiPagesBytes
  , parseOaiExportOrSingleBytes
  , mergeOaiFollowPages
  , serializeOaiRawPages
  ) where

import Collector.Core.Hash (encodeCanonicalJson)
import Collector.Vendors.OpenAI.ChatGPT.Types
  ( OaiConversationWire (..)
  , OaiFollowPage (..)
  , OaiListResponse
  , OaiMessage (..)
  )
import Data.Aeson (Value (..), eitherDecodeStrict, object, (.=))
import qualified Data.Aeson.KeyMap as Km
import Data.Aeson.Types (parseEither, parseJSON)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (partitionEithers)
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE

parseOaiListBytes :: BS.ByteString -> Either Text OaiListResponse
parseOaiListBytes raw =
  case (eitherDecodeStrict raw :: Either String OaiListResponse) of
    Left err -> Left (T.pack err)
    Right res -> Right res

parseOaiConversationBytes :: BS.ByteString -> Either Text OaiConversationWire
parseOaiConversationBytes raw =
  case (eitherDecodeStrict raw :: Either String OaiConversationWire) of
    Left err -> Left (T.pack err)
    Right conv -> Right conv

parseOaiFollowBytes :: BS.ByteString -> Either Text OaiFollowPage
parseOaiFollowBytes raw =
  case (eitherDecodeStrict raw :: Either String OaiFollowPage) of
    Left err -> Left (T.pack err)
    Right page -> Right page

-- | Parse one or more raw HTTP JSON payloads captured for a single ChatGPT
-- conversation (either one V1 payload, one V2 payload, or one V2 envelope plus
-- one or more cursor-paginated FollowConv pages).
parseOaiPagesBytes :: [BS.ByteString] -> Either Text OaiConversationWire
parseOaiPagesBytes [] = Left "No OpenAI JSON payloads provided"
parseOaiPagesBytes [single] = parseOaiConversationBytes single
parseOaiPagesBytes rawPages = do
  classified <- traverse classifyPage rawPages
  let convs = [c | Left c <- classified]
      follows = [f | Right f <- classified]
  case convs of
    [] -> Left "No primary OpenAI conversation envelope found among captured pages"
    (primary : _) -> Right (mergeOaiFollowPages primary follows)
  where
    classifyPage :: BS.ByteString -> Either Text (Either OaiConversationWire OaiFollowPage)
    classifyPage bs =
      case (eitherDecodeStrict bs :: Either String Value) of
        Left err -> Left (T.pack err)
        Right val@(Object o)
          | Km.member "mapping" o || Km.member "conversation_id" o || Km.member "current_node" o ->
              case (parseEither parseJSON val :: Either String OaiConversationWire) of
                Left err -> Left (T.pack err)
                Right c -> Right (Left c)
          | otherwise ->
              case (parseEither parseJSON val :: Either String OaiFollowPage) of
                Left err -> Left (T.pack err)
                Right f -> Right (Right f)
        Right _ -> Left "Expected JSON object for OpenAI page"

-- | Merge V2 follow-up pagination pages into the primary V2 conversation,
-- deduplicating overlapping message IDs while preserving first-seen order.
mergeOaiFollowPages :: OaiConversationWire -> [OaiFollowPage] -> OaiConversationWire
mergeOaiFollowPages conv [] = conv
mergeOaiFollowPages v1@(OaiV1Wire {}) _ = v1
mergeOaiFollowPages v2@(OaiV2Wire {}) follows =
  let combinedMsgs = dedupById (v2.ov2Messages <> concatMap (.ofpMessages) follows)
      lastPageInfo =
        case reverse [pi | f <- follows, Just pi <- [f.ofpPageInfo]] of
          (p : _) -> Just p
          [] -> v2.ov2PageInfo
   in v2 {ov2Messages = combinedMsgs, ov2PageInfo = lastPageInfo}
  where
    dedupById :: [OaiMessage] -> [OaiMessage]
    dedupById =
      reverse . snd . foldl' step (Map.empty :: Map.Map Text (), [])
      where
        step (seen, acc) msg
          | Map.member msg.omId seen = (seen, acc)
          | otherwise = (Map.insert msg.omId () seen, msg : acc)

-- | Parse either a single OpenAI conversation JSON object OR an official
-- OpenAI Data Export array (@conversations.json@).
parseOaiExportOrSingleBytes :: BS.ByteString -> Either Text [OaiConversationWire]
parseOaiExportOrSingleBytes raw =
  case (eitherDecodeStrict raw :: Either String Value) of
    Left err -> Left (T.pack err)
    Right (Array arr) ->
      let results = map (\v -> parseEither parseJSON v :: Either String OaiConversationWire) (foldr (:) [] arr)
          (errs, convs) = partitionEithers results
       in if null convs && not (null errs)
            then Left (T.pack (unlines (take 5 errs)))
            else Right convs
    Right obj@(Object _) ->
      case (parseEither parseJSON obj :: Either String OaiConversationWire) of
        Left err -> Left (T.pack err)
        Right conv -> Right [conv]
    Right _ -> Left "Expected JSON object or array for OpenAI export"

-- | Deterministically serialize raw OpenAI wire JSON page(s) for S3 archival.
-- Single-page captures are canonicalized directly; multi-page V2 captures are
-- wrapped in a canonical JSON envelope preserving every captured page verbatim.
serializeOaiRawPages :: [BS.ByteString] -> BS.ByteString
serializeOaiRawPages [] = "{}\n"
serializeOaiRawPages [single] =
  case (eitherDecodeStrict single :: Either String Value) of
    Right val -> BL.toStrict (encodeCanonicalJson val <> "\n")
    Left _ -> single
serializeOaiRawPages pages =
  let decodedPages =
        [ case (eitherDecodeStrict bs :: Either String Value) of
            Right v -> v
            Left _ -> String (TE.decodeUtf8With TEE.lenientDecode bs)
        | bs <- pages
        ]
      envelope =
        object
          [ "format" .= ("openai-paginated-pages" :: Text)
          , "page_count" .= length decodedPages
          , "pages" .= decodedPages
          ]
   in BL.toStrict (encodeCanonicalJson envelope <> "\n")
