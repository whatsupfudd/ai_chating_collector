{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Commands.FixGgAiTiming
  ( fixGgAiTimingCmd
  ) where

import Collector.Core.Model
  ( CanonicalConversation (..)
  , CanonicalMessage (..)
  , ChatAccountRow (..)
  )
import Collector.Infra.Store.AccountRepo (resolveAccountSelector)
import Collector.Infra.Store.RawVault (fetchRawBytes)
import Collector.Infra.Store.Types (renderStoreError)
import Collector.Vendors.Google.AiMode.Decoder
  ( decodeFramesToConversation
  , decodeNdjsonBytes
  )
import qualified Control.Exception as Cexc
import Control.Monad (forM, when)
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import qualified Data.ByteString as BS
import Data.Int (Int32, Int64)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified Data.Vector as V
import Hasql.Pool (Pool, use)
import Hasql.Session (statement)
import Hasql.Statement (Statement)
import qualified Hasql.TH as TH
import qualified Hasql.Transaction as Tx
import qualified Hasql.Transaction.Sessions as TxS
import Options.Cli (FixGgAiTimingCliOpts (..))
import qualified Options.Runtime as Rto
import qualified S3.S3Ops as S3Ops
import S3.Types (S3Conn)
import System.Exit (exitFailure)

data ConvRawTarget = ConvRawTarget
  { crtConvUid :: Int64
  , crtThreadId :: Text
  , crtSourceUrl :: Text
  , crtTitle :: Text
  , crtOldCreated :: Maybe UTCTime
  , crtOldUpdated :: Maybe UTCTime
  , crtS3Bucket :: Maybe Text
  , crtS3Key :: Maybe Text
  }
  deriving stock (Eq, Show)

data FixStats = FixStats
  { fsScanned :: !Int
  , fsUpdatedConvs :: !Int
  , fsUpdatedMsgs :: !Int
  , fsUnchanged :: !Int
  , fsNoTimestamp :: !Int
  , fsMissingRaw :: !Int
  , fsErrors :: !Int
  }
  deriving stock (Eq, Show)

emptyStats :: FixStats
emptyStats = FixStats 0 0 0 0 0 0 0

fixGgAiTimingCmd :: FixGgAiTimingCliOpts -> Rto.RunOptions -> IO ()
fixGgAiTimingCmd cliOpts rtOpts = do
  s3Conn <-
    case rtOpts.s3store of
      Nothing -> do
        putStrLn "@[fix-ggai-timing] ERROR: s3store is not configured in config.yaml; S3 access is required to scan raw captures."
        exitFailure
      Just s3Cfg -> pure (S3Ops.makeS3Conn s3Cfg)

  putStrLn $
    "@[fix-ggai-timing] scanning ingested google-aimode conversations from S3 raw vault"
      <> (if cliOpts.dryRunFGTO then " [DRY-RUN]" else "")
      <> maybe "" (\sel -> " (account=" <> T.unpack sel <> ")") cliOpts.accountFilterFGTO
      <> maybe "" (\lim -> " (limit=" <> show lim <> ")") cliOpts.limitFGTO

  eiResult <-
    Cexc.try $
      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool -> do
        mbAccountUid <-
          case cliOpts.accountFilterFGTO of
            Nothing -> pure Nothing
            Just sel -> do
              eiAcct <- resolveAccountSelector pool sel
              case eiAcct of
                Left stErr -> do
                  putStrLn $ "@[fix-ggai-timing] ERROR resolving account " <> T.unpack sel <> ": " <> T.unpack (renderStoreError stErr)
                  exitFailure
                Right acct -> pure (Just acct.carUid)

        eiRows <- use pool (statement mbAccountUid listGoogleAiModeConvsWithRawStmt)
        targetsAll <-
          case eiRows of
            Left poolErr -> do
              putStrLn $ "@[fix-ggai-timing] ERROR listing google-aimode conversations: " <> show poolErr
              exitFailure
            Right vec -> pure (map rowToTarget (V.toList vec))

        let targets =
              case cliOpts.limitFGTO of
                Just n | n > 0 -> take n targetsAll
                _ -> targetsAll

        putStrLn $ "@[fix-ggai-timing] found " <> show (length targets) <> " conversation(s) to inspect."
        stats <- processTargets pool s3Conn cliOpts.dryRunFGTO emptyStats targets
        putStrLn $
          "@[fix-ggai-timing] DONE: scanned="
            <> show stats.fsScanned
            <> " updated_convs="
            <> show stats.fsUpdatedConvs
            <> " updated_msgs="
            <> show stats.fsUpdatedMsgs
            <> " unchanged="
            <> show stats.fsUnchanged
            <> " no_timestamp="
            <> show stats.fsNoTimestamp
            <> " missing_raw="
            <> show stats.fsMissingRaw
            <> " errors="
            <> show stats.fsErrors

  case (eiResult :: Either Cexc.SomeException ()) of
    Left ex -> do
      putStrLn $ "@[fix-ggai-timing] UNHANDLED ERROR: " <> show ex
      exitFailure
    Right () -> pure ()

processTargets :: Pool -> S3Conn -> Bool -> FixStats -> [ConvRawTarget] -> IO FixStats
processTargets _ _ _ stats [] = pure stats
processTargets pool s3Conn dryRun stats (t : rest) = do
  let stats1 = stats {fsScanned = stats.fsScanned + 1}
  nextStats <-
    case (t.crtS3Bucket, t.crtS3Key) of
      (Just bucket, Just key) -> do
        eiRaw <- fetchRawObjectBytes s3Conn bucket key
        case eiRaw of
          Left s3Err -> do
            putStrLn $
              "  [ERR] conv="
                <> show t.crtConvUid
                <> " thread="
                <> T.unpack t.crtThreadId
                <> " s3="
                <> T.unpack key
                <> ": "
                <> T.unpack s3Err
            pure (stats1 {fsErrors = stats1.fsErrors + 1})
          Right rawBytes -> do
            let frames = decodeNdjsonBytes rawBytes
            case decodeFramesToConversation t.crtThreadId t.crtSourceUrl t.crtTitle frames of
              Nothing -> do
                putStrLn $
                  "  [WARN] conv="
                    <> show t.crtConvUid
                    <> " thread="
                    <> T.unpack t.crtThreadId
                    <> ": could not decode turns from S3 NDJSON ("
                    <> show (length frames)
                    <> " frame(s))"
                pure (stats1 {fsNoTimestamp = stats1.fsNoTimestamp + 1})
              Just conv -> do
                let hasAnyRemoteTs =
                      isJust conv.ccRemoteCreatedAt
                        || isJust conv.ccRemoteUpdatedAt
                        || any (\m -> isJust m.cmRemoteCreatedAt || isJust m.cmRemoteUpdatedAt) conv.ccMessages
                if not hasAnyRemoteTs
                  then pure (stats1 {fsNoTimestamp = stats1.fsNoTimestamp + 1})
                  else
                    if dryRun
                      then do
                        let convChanged =
                              (isJust conv.ccRemoteCreatedAt && conv.ccRemoteCreatedAt /= t.crtOldCreated)
                                || (isJust conv.ccRemoteUpdatedAt && conv.ccRemoteUpdatedAt /= t.crtOldUpdated)
                        when convChanged $
                          putStrLn $
                            "  [DRY-RUN] conv="
                              <> show t.crtConvUid
                              <> " thread="
                              <> T.unpack t.crtThreadId
                              <> " created: "
                              <> fmtMbTime t.crtOldCreated
                              <> " -> "
                              <> fmtMbTime conv.ccRemoteCreatedAt
                              <> " | updated: "
                              <> fmtMbTime t.crtOldUpdated
                              <> " -> "
                              <> fmtMbTime conv.ccRemoteUpdatedAt
                        pure $
                          if convChanged
                            then stats1 {fsUpdatedConvs = stats1.fsUpdatedConvs + 1}
                            else stats1 {fsUnchanged = stats1.fsUnchanged + 1}
                      else do
                        eiUpd <-
                          use pool $
                            TxS.transaction TxS.ReadCommitted TxS.Write $
                              applyTimingUpdateTx t.crtConvUid conv
                        case eiUpd of
                          Left poolErr -> do
                            putStrLn $
                              "  [ERR] conv="
                                <> show t.crtConvUid
                                <> " DB update failed: "
                                <> show poolErr
                            pure (stats1 {fsErrors = stats1.fsErrors + 1})
                          Right (convRows, msgRows) ->
                            if convRows > 0 || msgRows > 0
                              then do
                                putStrLn $
                                  "  [FIXED] conv="
                                    <> show t.crtConvUid
                                    <> " thread="
                                    <> T.unpack t.crtThreadId
                                    <> " created="
                                    <> fmtMbTime conv.ccRemoteCreatedAt
                                    <> " updated="
                                    <> fmtMbTime conv.ccRemoteUpdatedAt
                                    <> " (msgs_updated="
                                    <> show msgRows
                                    <> ")"
                                pure
                                  ( stats1
                                      { fsUpdatedConvs = stats1.fsUpdatedConvs + (if convRows > 0 then 1 else 0)
                                      , fsUpdatedMsgs = stats1.fsUpdatedMsgs + fromIntegral msgRows
                                      }
                                  )
                              else pure (stats1 {fsUnchanged = stats1.fsUnchanged + 1})
      _ -> do
        putStrLn $
          "  [SKIP] conv="
            <> show t.crtConvUid
            <> " thread="
            <> T.unpack t.crtThreadId
            <> ": no S3 raw_object linked"
        pure (stats1 {fsMissingRaw = stats1.fsMissingRaw + 1})

  processTargets pool s3Conn dryRun nextStats rest

-- | Update conversation & per-message remote timestamps only when the extracted
-- S3 timestamp differs from what is currently stored in PostgreSQL.
applyTimingUpdateTx :: Int64 -> CanonicalConversation -> Tx.Transaction (Int64, Int64)
applyTimingUpdateTx convUid conv = do
  convRows <-
    Tx.statement
      (convUid, conv.ccRemoteCreatedAt, conv.ccRemoteUpdatedAt)
      updateConvRemoteTimesIfChangedStmt
  msgCounts <-
    forM (zip [0 :: Int32 ..] conv.ccMessages) $ \(seqNo, msg) ->
      if isJust msg.cmRemoteCreatedAt || isJust msg.cmRemoteUpdatedAt
        then
          Tx.statement
            (convUid, seqNo, msg.cmRemoteCreatedAt, msg.cmRemoteUpdatedAt)
            updateMsgRemoteTimesIfChangedStmt
        else pure 0
  pure (convRows, sum msgCounts)

-- | Isolated S3 raw-object download helper. Delegates to RawVault.fetchRawBytes.
fetchRawObjectBytes :: S3Conn -> Text -> Text -> IO (Either Text BS.ByteString)
fetchRawObjectBytes = fetchRawBytes

fmtMbTime :: Maybe UTCTime -> String
fmtMbTime Nothing = "NULL"
fmtMbTime (Just t) = iso8601Show t

rowToTarget ::
  (Int64, Text, Text, Text, Maybe UTCTime, Maybe UTCTime, Maybe Text, Maybe Text) ->
  ConvRawTarget
rowToTarget (uid, tid, url, ttl, oldC, oldU, mbBkt, mbKey) =
  ConvRawTarget
    { crtConvUid = uid
    , crtThreadId = tid
    , crtSourceUrl = url
    , crtTitle = ttl
    , crtOldCreated = oldC
    , crtOldUpdated = oldU
    , crtS3Bucket = mbBkt
    , crtS3Key = mbKey
    }

listGoogleAiModeConvsWithRawStmt ::
  Statement
    (Maybe Int64)
    (V.Vector (Int64, Text, Text, Text, Maybe UTCTime, Maybe UTCTime, Maybe Text, Maybe Text))
listGoogleAiModeConvsWithRawStmt =
  [TH.vectorStatement|
    select
      c.uid :: int8,
      c.vendor_thread_id :: text,
      c.source_url :: text,
      c.title :: text,
      c.remote_created_at :: timestamptz?,
      c.remote_updated_at :: timestamptz?,
      ro.s3_bucket :: text?,
      ro.s3_key :: text?
    from chat.conversation c
    left join lateral (
      select r.s3_bucket, r.s3_key
      from chat.raw_object r
      where (c.latest_raw_fk is not null and r.uid = c.latest_raw_fk)
         or (c.latest_raw_fk is null and r.account_fk = c.account_fk and r.vendor_thread_id = c.vendor_thread_id)
      order by (r.uid = c.latest_raw_fk) desc nulls last, r.captured_at desc, r.uid desc
      limit 1
    ) ro on true
    where c.vendor = 'google-aimode'
      and ($1 :: int8? is null or c.account_fk = $1 :: int8?)
    order by c.uid asc
  |]

updateConvRemoteTimesIfChangedStmt :: Statement (Int64, Maybe UTCTime, Maybe UTCTime) Int64
updateConvRemoteTimesIfChangedStmt =
  [TH.rowsAffectedStatement|
    update chat.conversation
    set
      remote_created_at = coalesce($2 :: timestamptz?, remote_created_at),
      remote_updated_at = coalesce($3 :: timestamptz?, remote_updated_at)
    where uid = $1 :: int8
      and (
        remote_created_at is distinct from coalesce($2 :: timestamptz?, remote_created_at)
        or remote_updated_at is distinct from coalesce($3 :: timestamptz?, remote_updated_at)
      )
  |]

updateMsgRemoteTimesIfChangedStmt :: Statement (Int64, Int32, Maybe UTCTime, Maybe UTCTime) Int64
updateMsgRemoteTimesIfChangedStmt =
  [TH.rowsAffectedStatement|
    update chat.message
    set
      remote_created_at = coalesce($3 :: timestamptz?, remote_created_at),
      remote_updated_at = coalesce($4 :: timestamptz?, remote_updated_at)
    where conversation_fk = $1 :: int8
      and seq_no = $2 :: int4
      and (
        remote_created_at is distinct from coalesce($3 :: timestamptz?, remote_created_at)
        or remote_updated_at is distinct from coalesce($4 :: timestamptz?, remote_updated_at)
      )
  |]
