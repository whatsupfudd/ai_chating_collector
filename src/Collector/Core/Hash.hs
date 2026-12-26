{-# LANGUAGE DerivingStrategies #-}

module Collector.Core.Hash
  ( Digest256 (..)
  , digestHex
  , parseDigestHex
  , hashRawBytes
  , hashLazyBytes
  , encodeCanonicalJson
  , hashCanonicalValue
  , NormalizedBlock (..)
  , NormalizedMessage (..)
  , NormalizedConversation (..)
  , hashBlock
  , normalizeBlock
  , hashNormalizedMessage
  , normalizeMessage
  , normalizeConversation
  ) where

import Collector.Core.Model
  ( CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , blockKindToText
  , messageRoleToText
  )
import Collector.Core.Types (vendorSlug)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.Aeson as Ae
import qualified Data.Aeson.Key as Ak
import qualified Data.Aeson.KeyMap as Km
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Builder as Bb
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.Int (Int32)
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | Strict 32-byte SHA-256 digest matching PostgreSQL BYTEA columns constrained
-- by @CHECK (octet_length(...) = 32)@.
newtype Digest256 = Digest256
  { unDigest256 :: ByteString
  }
  deriving stock (Eq, Ord)

instance Show Digest256 where
  show d = "Digest256 \"" <> T.unpack (digestHex d) <> "\""

digestHex :: Digest256 -> Text
digestHex (Digest256 bs) = TE.decodeUtf8 (B16.encode bs)

parseDigestHex :: Text -> Either Text Digest256
parseDigestHex rawHex =
  let clean = T.toLower (T.strip rawHex)
   in case B16.decode (TE.encodeUtf8 clean) of
        Left err -> Left ("Invalid hex SHA-256 digest: " <> T.pack err)
        Right bs
          | BS.length bs /= 32 ->
              Left ("Expected 32-byte SHA-256 digest (64 hex chars), got " <> T.pack (show (BS.length bs)) <> " bytes")
          | otherwise -> Right (Digest256 bs)

hashRawBytes :: ByteString -> Digest256
hashRawBytes = Digest256 . SHA256.hash

hashLazyBytes :: BL.ByteString -> Digest256
hashLazyBytes = Digest256 . SHA256.hashlazy

-- | Deterministic canonical JSON serializer (keys sorted lexicographically at
-- every object nesting depth, inspired by DocImport's OpenAI.Content.Hash).
encodeCanonicalJson :: Value -> BL.ByteString
encodeCanonicalJson = Bb.toLazyByteString . buildValue
  where
    buildValue :: Value -> Bb.Builder
    buildValue val =
      case val of
        Object obj -> buildObject obj
        Array arr -> "[" <> joinComma (map buildValue (toList arr)) <> "]"
        String txt -> Bb.lazyByteString (encode txt)
        Number num -> Bb.lazyByteString (encode num)
        Bool flag -> if flag then "true" else "false"
        Null -> "null"

    buildObject :: Ae.Object -> Bb.Builder
    buildObject obj =
      let sortedEntries = sortOn (Ak.toText . fst) (Km.toList obj)
          renderPair (k, v) = Bb.lazyByteString (encode (Ak.toText k)) <> ":" <> buildValue v
       in "{" <> joinComma (map renderPair sortedEntries) <> "}"

    joinComma :: [Bb.Builder] -> Bb.Builder
    joinComma [] = mempty
    joinComma (firstB : restB) = firstB <> foldMap ("," <>) restB

hashCanonicalValue :: Value -> Digest256
hashCanonicalValue = hashLazyBytes . encodeCanonicalJson

-- ----------------------------------------------------------------------------
-- Normalized Sequence Types Ready for 'chat.*' Persistence
-- ----------------------------------------------------------------------------

data NormalizedBlock = NormalizedBlock
  { nbBlockSeq :: Int32
  , nbBlock :: CanonicalBlock
  , nbSha256 :: Digest256
  }
  deriving stock (Eq, Show)

data NormalizedMessage = NormalizedMessage
  { nmSeqNo :: Int32
  , nmMessage :: CanonicalMessage
  , nmBlocks :: [NormalizedBlock]
  , nmSha256 :: Digest256
  }
  deriving stock (Eq, Show)

data NormalizedConversation = NormalizedConversation
  { ncConversation :: CanonicalConversation
  , ncMessages :: [NormalizedMessage]
  , ncMessageCount :: Int32
  , ncContentSha256 :: Digest256
  }
  deriving stock (Eq, Show)

-- | Hash a content block independent of volatile DB primary keys or timestamps.
hashBlock :: CanonicalBlock -> Digest256
hashBlock blk =
  hashCanonicalValue $
    object
      [ "kind" .= blockKindToText blk.cbKind
      , "language" .= blk.cbLanguage
      , "title" .= blk.cbTitle
      , "body_text" .= blk.cbBodyText
      , "structured_payload" .= blk.cbStructuredPayload
      ]

normalizeBlock :: Int32 -> CanonicalBlock -> NormalizedBlock
normalizeBlock seqIdx blk =
  NormalizedBlock
    { nbBlockSeq = seqIdx
    , nbBlock = blk
    , nbSha256 = hashBlock blk
    }

-- | Hash a message from its role, author, completion state, and ordered block
-- digests. Excludes ingestion wall-clock times so unchanged messages retain
-- identical hashes across repeated polls.
hashNormalizedMessage :: CanonicalMessage -> [NormalizedBlock] -> Digest256
hashNormalizedMessage msg normBlocks =
  hashCanonicalValue $
    object
      [ "role" .= messageRoleToText msg.cmRole
      , "author_name" .= msg.cmAuthorName
      , "is_complete" .= msg.cmIsComplete
      , "blocks"
          .= [ object
                 [ "block_seq" .= nb.nbBlockSeq
                 , "block_sha256" .= digestHex nb.nbSha256
                 ]
             | nb <- normBlocks
             ]
      ]

normalizeMessage :: Int32 -> CanonicalMessage -> NormalizedMessage
normalizeMessage seqIdx msg =
  let normBlocks = zipWith normalizeBlock [0 :: Int32 ..] msg.cmBlocks
   in NormalizedMessage
        { nmSeqNo = seqIdx
        , nmMessage = msg
        , nmBlocks = normBlocks
        , nmSha256 = hashNormalizedMessage msg normBlocks
        }

-- | Assign dense 0-based sequence numbers (seq_no = 0 .. N-1) to any ordered
-- message list without requiring alternating user/assistant turns, and compute
-- the conversation-level content SHA-256.
normalizeConversation :: CanonicalConversation -> NormalizedConversation
normalizeConversation conv =
  let normMsgs = zipWith normalizeMessage [0 :: Int32 ..] conv.ccMessages
      msgCount = fromIntegral (length normMsgs) :: Int32
      convDigest =
        hashCanonicalValue $
          object
            [ "vendor" .= vendorSlug conv.ccVendor
            , "vendor_thread_id" .= conv.ccVendorThreadId
            , "title" .= conv.ccTitle
            , "active_leaf_vendor_id" .= conv.ccActiveLeafVendorId
            , "messages"
                .= [ object
                       [ "seq_no" .= nm.nmSeqNo
                       , "msg_sha256" .= digestHex nm.nmSha256
                       ]
                   | nm <- normMsgs
                   ]
            ]
   in NormalizedConversation
        { ncConversation = conv
        , ncMessages = normMsgs
        , ncMessageCount = msgCount
        , ncContentSha256 = convDigest
        }
