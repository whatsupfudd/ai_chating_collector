{-# LANGUAGE DerivingStrategies #-}

module Collector.Infra.Store.RawVault
  ( VaultStoreOutcome (..)
  , VaultReceipt (..)
  , captureFileExtension
  , defaultCaptureContentType
  , sanitizeKeySegment
  , buildRawS3Key
  , serializeBundleNdjson
  , verifyFetchedBytes
  , archiveRawCapture
  , fetchArchivedRawBytes
  , fetchRawBytes 
  ) where

import Collector.Core.Hash
  ( Digest256 (..)
  , digestHex
  , encodeCanonicalJson
  , hashRawBytes
  )
import Collector.Core.Model
  ( ChatAccountRow (..)
  , RawCaptureKind (..)
  , RawObjectRow (..)
  , RawObjectSpec (..)
  )
import Collector.Core.Types
  ( CapturedWireFrame (..)
  , InterrogationBundle (..)
  , InterrogationReport (..)
  , VendorId
  , vendorSlug
  )
import Collector.Infra.Store.RawRepo
  ( findExistingRawObject
  , getRawObjectByUid
  , registerRawObject
  )
import Collector.Infra.Store.Types (renderStoreError)
import Data.Aeson (object, (.=))
import qualified Data.ByteString as Bs
import qualified Data.ByteString.Lazy as Lbs
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Hasql.Pool (Pool)
import qualified S3.S3Ops as S3Ops
import S3.Types (S3Conn (..))

data VaultStoreOutcome
  = RawUploadedNew
  | RawDeduplicatedExisting
  deriving stock (Eq, Show)

data VaultReceipt = VaultReceipt
  { vrOutcome :: VaultStoreOutcome
  , vrRawRow :: RawObjectRow
  , vrDigest :: Digest256
  }
  deriving stock (Eq, Show)

captureFileExtension :: RawCaptureKind -> Text
captureFileExtension kind =
  case kind of
    CaptureNdjsonBundle -> "ndjson"
    CaptureOaiJson -> "json"
    CaptureClaudeJson -> "json"
    CaptureGeminiDom -> "html"
    CaptureDomSnapshot -> "html"
    CaptureDiscoveryList -> "json"
    CaptureProbeBundle -> "ndjson"

defaultCaptureContentType :: RawCaptureKind -> Text
defaultCaptureContentType kind =
  case kind of
    CaptureNdjsonBundle -> "application/x-ndjson"
    CaptureOaiJson -> "application/json"
    CaptureClaudeJson -> "application/json"
    CaptureGeminiDom -> "text/html; charset=utf-8"
    CaptureDomSnapshot -> "text/html; charset=utf-8"
    CaptureDiscoveryList -> "application/json"
    CaptureProbeBundle -> "application/x-ndjson"

-- | Sanitize an arbitrary vendor thread identifier into a safe, bounded S3 key
-- path segment ([A-Za-z0-9._-], max 96 chars).
sanitizeKeySegment :: Text -> Text
sanitizeKeySegment raw =
  let trimmed = T.strip raw
      mapped = T.map (\c -> if isSafeKeyChar c then c else '_') trimmed
      collapsed =
        T.intercalate
          "_"
          (filter (not . T.null) (T.splitOn "_" mapped))
      strippedDots = T.dropWhile (== '.') (T.dropWhileEnd (== '.') collapsed)
      bounded = T.take 96 strippedDots
   in if T.null bounded then "_unassigned" else bounded
  where
    isSafeKeyChar :: Char -> Bool
    isSafeKeyChar c =
      isAsciiLower c
        || isAsciiUpper c
        || isDigit c
        || c == '-'
        || c == '_'
        || c == '.'

-- | Construct a deterministic content-addressed S3 object key:
-- @raw/<vendor>/<account_eid>/<thread_id>/<YYYY>/<MM>/<DD>/<sha256>.<ext>@
buildRawS3Key ::
  VendorId ->
  UUID ->
  Maybe Text ->
  RawCaptureKind ->
  UTCTime ->
  Digest256 ->
  Text
buildRawS3Key vendor accountEid mbThreadId captureKind capturedAt digest =
  let threadSeg =
        case mbThreadId of
          Just tid | not (T.null (T.strip tid)) -> sanitizeKeySegment tid
          _ -> "_account"
      datePath = T.pack (formatTime defaultTimeLocale "%Y/%m/%d" capturedAt)
      ext = captureFileExtension captureKind
   in T.intercalate
        "/"
        [ "raw"
        , vendorSlug vendor
        , UUID.toText accountEid
        , threadSeg
        , datePath
        , digestHex digest <> "." <> ext
        ]

-- | Serialize an 'InterrogationBundle' into canonical newline-delimited JSON
-- (.ndjson) compatible with single's CaptureFrame format while excluding
-- per-poll wall-clock timestamps so unchanged captures produce identical
-- SHA-256 digests across repeated daemon cycles.
serializeBundleNdjson :: InterrogationBundle -> Bs.ByteString
serializeBundleNdjson bundle =
  let rep = bundle.bundleReport
      sid = rep.reportTargetId
      wireLines =
        [ encodeCanonicalJson $
            object
              [ "base64Encoded" .= wf.base64EncodedWF
              , "body" .= wf.bodyWF
              , "kind" .= ("wire" :: Text)
              , "mimeType" .= wf.mimeTypeWF
              , "seq" .= idx
              , "sessionId" .= sid
              , "status" .= wf.statusWF
              , "url" .= wf.urlWF
              ]
        | (idx, wf) <- zip [0 :: Int ..] bundle.bundleWireFrames
        ]
      domLines =
        if T.null (T.strip bundle.bundleDomHtml)
          then []
          else
            [ encodeCanonicalJson $
                object
                  [ "body" .= bundle.bundleDomHtml
                  , "kind" .= ("dom_snapshot" :: Text)
                  , "sessionId" .= sid
                  , "title" .= rep.reportPageTitle
                  , "url" .= rep.reportFinalUrl
                  ]
            ]
      allLines =
        case wireLines <> domLines of
          [] ->
            [ encodeCanonicalJson $
                object
                  [ "kind" .= ("probe_empty" :: Text)
                  , "sessionId" .= sid
                  , "title" .= rep.reportPageTitle
                  , "url" .= rep.reportFinalUrl
                  ]
            ]
          nonEmptyLines -> nonEmptyLines
   in Lbs.toStrict (Lbs.intercalate "\n" allLines <> "\n")

-- | Verify that bytes retrieved from S3 match the byte length and 32-byte
-- SHA-256 digest ledgered in @chat.raw_object@.
verifyFetchedBytes :: RawObjectRow -> Bs.ByteString -> Either Text ()
verifyFetchedBytes row actualBytes =
  let actualLen = fromIntegral (Bs.length actualBytes) :: Int64
      actualDigest = hashRawBytes actualBytes
   in if actualLen /= row.rorByteSize
        then
          Left
            ( "S3 object byte size mismatch for "
                <> row.rorS3Bucket
                <> "/"
                <> row.rorS3Key
                <> ": expected "
                <> T.pack (show row.rorByteSize)
                <> " bytes, got "
                <> T.pack (show actualLen)
            )
        else
          if actualDigest.unDigest256 /= row.rorSha256
            then
              Left
                ( "S3 object SHA-256 integrity mismatch for "
                    <> row.rorS3Bucket
                    <> "/"
                    <> row.rorS3Key
                    <> ": computed "
                    <> digestHex actualDigest
                )
            else Right ()

-- | Content-addressed S3 + PostgreSQL dual-store write:
--   1. Computes the 32-byte SHA-256 digest of @rawBytes@.
--   2. Checks @chat.raw_object@ for an existing capture matching
--      @(account_fk, vendor_thread_id, sha256)@; if present, skips the S3 PUT.
--   3. Otherwise ensures the target bucket exists, uploads @rawBytes@ to S3 via
--      @minio-hs@, and registers the object row in @chat.raw_object@.
archiveRawCapture ::
  Pool ->
  S3Conn ->
  ChatAccountRow ->
  Maybe Text ->
  RawCaptureKind ->
  Maybe Text ->
  UTCTime ->
  Bs.ByteString ->
  IO (Either Text VaultReceipt)
archiveRawCapture pool s3Conn acct mbThreadId captureKind mbContentType capturedAt rawBytes = do
  let digest = hashRawBytes rawBytes
      byteSize = fromIntegral (Bs.length rawBytes) :: Int64
      cleanThread =
        case mbThreadId of
          Just t | not (T.null (T.strip t)) -> Just (T.strip t)
          _ -> Nothing
  eiExisting <- findExistingRawObject pool acct.carUid cleanThread digest
  case eiExisting of
    Left stErr -> pure (Left (renderStoreError stErr))
    Right (Just existingRow) ->
      pure $
        Right
          VaultReceipt
            { vrOutcome = RawDeduplicatedExisting
            , vrRawRow = existingRow
            , vrDigest = digest
            }
    Right Nothing -> do
      eiBucket <- S3Ops.ensureBucket s3Conn
      case eiBucket of
        Left s3Err -> pure (Left (T.pack s3Err))
        Right () -> do
          let s3Key =
                buildRawS3Key
                  acct.carVendor
                  acct.carEid
                  cleanThread
                  captureKind
                  capturedAt
                  digest
              cType =
                case mbContentType of
                  Just ct | not (T.null (T.strip ct)) -> T.strip ct
                  _ -> defaultCaptureContentType captureKind
          eiPut <- S3Ops.putBytesWithContentType s3Conn s3Key cType rawBytes
          case eiPut of
            Left putErr -> pure (Left (T.pack putErr))
            Right () -> do
              let spec =
                    RawObjectSpec
                      { rosAccountUid = acct.carUid
                      , rosVendorThreadId = cleanThread
                      , rosCaptureKind = captureKind
                      , rosContentType = cType
                      , rosS3Bucket = s3Conn.bucketCn
                      , rosS3Key = s3Key
                      , rosSha256 = digest.unDigest256
                      , rosByteSize = byteSize
                      }
              eiRow <- registerRawObject pool spec
              pure $ case eiRow of
                Left stErr -> Left (renderStoreError stErr)
                Right row ->
                  Right
                    VaultReceipt
                      { vrOutcome = RawUploadedNew
                      , vrRawRow = row
                      , vrDigest = digest
                      }

-- | Retrieve an archived raw payload from S3 by its @chat.raw_object.uid@ and
-- verify byte-size and SHA-256 integrity against the PostgreSQL ledger row.
fetchArchivedRawBytes ::
  Pool ->
  S3Conn ->
  Int64 ->
  IO (Either Text (RawObjectRow, Bs.ByteString))
fetchArchivedRawBytes pool s3Conn rawUid = do
  eiMbRow <- getRawObjectByUid pool rawUid
  case eiMbRow of
    Left stErr -> pure (Left (renderStoreError stErr))
    Right Nothing ->
      pure (Left ("chat.raw_object uid=" <> T.pack (show rawUid) <> " not found"))
    Right (Just row) -> do
      let scopedConn = S3Ops.withBucket s3Conn row.rorS3Bucket
      eiBytes <- S3Ops.getBytes scopedConn row.rorS3Key
      case eiBytes of
        Left s3Err -> pure (Left (T.pack s3Err))
        Right bytes ->
          pure $ case verifyFetchedBytes row bytes of
            Left integrityErr -> Left integrityErr
            Right () -> Right (row, bytes)


-- | Download a raw archived capture from S3 by explicit bucket and object key.
fetchRawBytes :: S3Conn -> Text -> Text -> IO (Either Text Bs.ByteString)
fetchRawBytes s3Conn bucketName objectKey = do
  eiBytes <- S3Ops.getBytes s3Conn objectKey
  case eiBytes of
    Left s3Err -> pure (Left (T.pack s3Err))
    Right bytes -> pure (Right bytes)