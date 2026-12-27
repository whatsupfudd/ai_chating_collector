module Collector.Vendors.Anthropic.Claude.WireParser
  ( parseClaudeOrgsBytes
  , parseClaudeListBytes
  , parseClaudeConversationBytes
  , parseClaudeExportOrSingleBytes
  , serializeClaudeRawJson
  ) where

import Collector.Core.Hash (encodeCanonicalJson)
import Collector.Vendors.Anthropic.Claude.Types
  ( ClaudeConversationWire
  , ClaudeListItem
  , ClaudeOrg
  )
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.Types (parseEither, parseJSON)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (partitionEithers)
import Data.Text (Text)
import qualified Data.Text as T

parseClaudeOrgsBytes :: BS.ByteString -> Either Text [ClaudeOrg]
parseClaudeOrgsBytes raw =
  case (eitherDecodeStrict raw :: Either String [ClaudeOrg]) of
    Left err -> Left (T.pack err)
    Right orgs -> Right orgs

parseClaudeListBytes :: BS.ByteString -> Either Text [ClaudeListItem]
parseClaudeListBytes raw =
  case (eitherDecodeStrict raw :: Either String [ClaudeListItem]) of
    Left err -> Left (T.pack err)
    Right items -> Right items

parseClaudeConversationBytes :: BS.ByteString -> Either Text ClaudeConversationWire
parseClaudeConversationBytes raw =
  case (eitherDecodeStrict raw :: Either String ClaudeConversationWire) of
    Left err -> Left (T.pack err)
    Right conv -> Right conv

-- | Parse either a single Claude thread JSON object OR an official Claude
-- Privacy Export array (@conversations.json@).
parseClaudeExportOrSingleBytes :: BS.ByteString -> Either Text [ClaudeConversationWire]
parseClaudeExportOrSingleBytes raw =
  case (eitherDecodeStrict raw :: Either String Value) of
    Left err -> Left (T.pack err)
    Right (Array arr) ->
      let results = map (\v -> parseEither parseJSON v :: Either String ClaudeConversationWire) (foldr (:) [] arr)
          (errs, convs) = partitionEithers results
       in if null convs && not (null errs)
            then Left (T.pack (unlines (take 5 errs)))
            else Right convs
    Right obj@(Object _) ->
      case (parseEither parseJSON obj :: Either String ClaudeConversationWire) of
        Left err -> Left (T.pack err)
        Right conv -> Right [conv]
    Right _ -> Left "Expected JSON object or array for Claude conversation export"

serializeClaudeRawJson :: BS.ByteString -> BS.ByteString
serializeClaudeRawJson raw =
  case (eitherDecodeStrict raw :: Either String Value) of
    Right val -> BL.toStrict (encodeCanonicalJson val <> "\n")
    Left _ -> raw
