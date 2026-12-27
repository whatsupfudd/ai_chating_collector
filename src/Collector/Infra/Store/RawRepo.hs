module Collector.Infra.Store.RawRepo
  ( validateRawObjectSpec
  , findExistingRawObject
  , registerRawObject
  , getRawObjectByUid
  ) where

import Collector.Core.Hash (Digest256 (..))
import Collector.Core.Model
  ( RawObjectRow (..)
  , RawObjectSpec (..)
  , parseRawCaptureKind
  , rawCaptureKindToText
  )
import qualified Collector.Infra.Store.Statements as St
import Collector.Infra.Store.Types (StoreError (..))
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Hasql.Pool (Pool, UsageError, use)
import qualified Hasql.Session as Ses
import qualified Hasql.Transaction as Tx
import qualified Hasql.Transaction.Sessions as Txs

validateRawObjectSpec :: RawObjectSpec -> Either StoreError RawObjectSpec
validateRawObjectSpec spec
  | T.null (T.strip spec.rosS3Bucket) =
      Left (StoreValidationError "raw_object s3_bucket must not be empty")
  | T.null (T.strip spec.rosS3Key) =
      Left (StoreValidationError "raw_object s3_key must not be empty")
  | BS.length spec.rosSha256 /= 32 =
      Left
        ( StoreValidationError
            ( "raw_object sha256 must be exactly 32 bytes, got "
                <> T.pack (show (BS.length spec.rosSha256))
            )
        )
  | spec.rosByteSize < 0 =
      Left (StoreValidationError "raw_object byte_size must be >= 0")
  | otherwise =
      let cleanThread =
            case spec.rosVendorThreadId of
              Just tid | not (T.null (T.strip tid)) -> Just (T.strip tid)
              _ -> Nothing
          cType =
            if T.null (T.strip spec.rosContentType)
              then "application/octet-stream"
              else T.strip spec.rosContentType
       in Right
            spec
              { rosVendorThreadId = cleanThread
              , rosContentType = cType
              , rosS3Bucket = T.strip spec.rosS3Bucket
              , rosS3Key = T.strip spec.rosS3Key
              }

-- | Check whether an identical raw capture (by account, optional thread ID, and
-- 32-byte SHA-256 digest) is already ledgered in @chat.raw_object@, avoiding
-- duplicate S3 uploads in COL-WD02-D.
findExistingRawObject ::
  Pool ->
  Int64 ->
  Maybe Text ->
  Digest256 ->
  IO (Either StoreError (Maybe RawObjectRow))
findExistingRawObject pool accountUid mbThreadId digest = do
  let cleanThread =
        case mbThreadId of
          Just t | not (T.null (T.strip t)) -> Just (T.strip t)
          _ -> Nothing
  eiMbUid <-
    use pool $
      case cleanThread of
        Nothing ->
          Ses.statement (accountUid, digest.unDigest256) St.selectRawUidByAccountNullThreadShaStmt
        Just tid ->
          Ses.statement (accountUid, tid, digest.unDigest256) St.selectRawUidByAccountThreadShaStmt
  case eiMbUid of
    Left uErr -> pure (Left (fromUsage uErr))
    Right Nothing -> pure (Right Nothing)
    Right (Just uid) -> getRawObjectByUid pool uid

-- | Idempotently register an S3 raw capture in @chat.raw_object@. If the same
-- @(account_fk, vendor_thread_id, sha256)@ or @(s3_bucket, s3_key)@ is already
-- present, returns the existing row.
registerRawObject :: Pool -> RawObjectSpec -> IO (Either StoreError RawObjectRow)
registerRawObject pool rawSpec =
  case validateRawObjectSpec rawSpec of
    Left err -> pure (Left err)
    Right spec -> do
      eiUid <-
        use pool $
          Txs.transaction Txs.ReadCommitted Txs.Write $ do
            mbBySha <-
              case spec.rosVendorThreadId of
                Nothing ->
                  Tx.statement (spec.rosAccountUid, spec.rosSha256) St.selectRawUidByAccountNullThreadShaStmt
                Just tid ->
                  Tx.statement (spec.rosAccountUid, tid, spec.rosSha256) St.selectRawUidByAccountThreadShaStmt
            case mbBySha of
              Just existingUid -> pure existingUid
              Nothing -> do
                mbByKey <-
                  Tx.statement (spec.rosS3Bucket, spec.rosS3Key) St.selectRawUidByBucketKeyStmt
                case mbByKey of
                  Just existingKeyUid -> pure existingKeyUid
                  Nothing ->
                    Tx.statement
                      ( spec.rosAccountUid
                      , spec.rosVendorThreadId
                      , rawCaptureKindToText spec.rosCaptureKind
                      , spec.rosContentType
                      , spec.rosS3Bucket
                      , spec.rosS3Key
                      , spec.rosSha256
                      , spec.rosByteSize
                      )
                      St.insertRawObjectStmt
      case eiUid of
        Left uErr -> pure (Left (fromUsage uErr))
        Right uid -> do
          eiMb <- getRawObjectByUid pool uid
          pure $ case eiMb of
            Left err -> Left err
            Right Nothing -> Left (StoreNotFound ("chat.raw_object uid=" <> T.pack (show uid)))
            Right (Just row) -> Right row

getRawObjectByUid :: Pool -> Int64 -> IO (Either StoreError (Maybe RawObjectRow))
getRawObjectByUid pool uid = do
  eiMb <- use pool (Ses.statement uid St.selectRawObjectByUidStmt)
  pure $ case eiMb of
    Left uErr -> Left (fromUsage uErr)
    Right Nothing -> Right Nothing
    Right (Just tup) -> Just <$> decodeRawObjectRow tup

decodeRawObjectRow :: St.RawObjectTuple -> Either StoreError RawObjectRow
decodeRawObjectRow (uid, eid, acctFk, mbTid, kindTxt, cType, bkt, key, sha, sz, capAt) =
  case parseRawCaptureKind kindTxt of
    Nothing -> Left (StoreDecodeError ("Unknown raw_object capture_kind: " <> kindTxt))
    Just kind ->
      Right
        RawObjectRow
          { rorUid = uid
          , rorEid = eid
          , rorAccountUid = acctFk
          , rorVendorThreadId = mbTid
          , rorCaptureKind = kind
          , rorContentType = cType
          , rorS3Bucket = bkt
          , rorS3Key = key
          , rorSha256 = sha
          , rorByteSize = sz
          , rorCapturedAt = capAt
          }

fromUsage :: UsageError -> StoreError
fromUsage = StoreUsageError . T.pack . show
