module Collector.Infra.Store.ConvRepo
  ( upsertConversation
  , loadConversation
  , loadConversationByUid
  , listKnownThreadIdsByAccount
  , listKnownThreadWatermarksByAccount
  , listConversationOverviews
  , listMessageRevisions
  , countConversationHeaderRevisions
  ) where

import Collector.Core.Hash
  ( Digest256 (..)
  , NormalizedBlock (..)
  , NormalizedConversation (..)
  , NormalizedMessage (..)
  , normalizeConversation
  )
import Collector.Core.Model
  ( CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , archiveReasonToText
  , blockKindToText
  , messageRoleToText
  , parseArchiveReason
  , parseBlockKind
  , parseMessageRole
  )
import Collector.Core.Types (parseVendorId, vendorSlug)
import Collector.Infra.Store.DeltaPlan
  ( ArchivedMessagePlan (..)
  , ConversationDeltaPlan (..)
  , UpdateSequencePlan (..)
  , planConversationDelta
  )
import qualified Collector.Infra.Store.Statements as St
import Collector.Infra.Store.Types
  ( ConversationOverviewRow (..)
  , MessageRevisionRow (..)
  , PersistedBlock (..)
  , PersistedConversation (..)
  , PersistedMessage (..)
  , StoreError (..)
  , UpsertOutcome (..)
  , UpsertReport (..)
  )
import Control.Monad (forM, forM_, when)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime)
import qualified Data.Vector as V
import Hasql.Pool (Pool, UsageError, use)
import qualified Hasql.Session as Ses
import qualified Hasql.Transaction as Tx
import qualified Hasql.Transaction.Sessions as Txs

-- | Atomically upsert a unified 'CanonicalConversation' and its non-alternating
-- ordered message sequence under @RepeatableRead@ isolation.
upsertConversation ::
  Pool ->
  Int64 ->
  Maybe Int64 ->
  CanonicalConversation ->
  IO (Either StoreError UpsertReport)
upsertConversation pool accountUid mbRawObjectFk rawConv =
  let threadId = T.strip rawConv.ccVendorThreadId
      srcUrl = T.strip rawConv.ccSourceUrl
   in if T.null threadId
        then pure (Left (StoreValidationError "vendor_thread_id must not be empty"))
        else
          if T.null srcUrl
            then pure (Left (StoreValidationError "source_url must not be empty"))
            else do
              now <- getCurrentTime
              let cleanConv =
                    rawConv
                      { ccVendorThreadId = threadId
                      , ccSourceUrl = srcUrl
                      }
                  normConv = normalizeConversation cleanConv
              eiTx <-
                use pool $
                  Txs.transaction Txs.RepeatableRead Txs.Write $
                    upsertConversationTx accountUid mbRawObjectFk now normConv
              pure $ case eiTx of
                Left uErr -> Left (fromUsage uErr)
                Right innerEither -> innerEither

upsertConversationTx ::
  Int64 ->
  Maybe Int64 ->
  UTCTime ->
  NormalizedConversation ->
  Tx.Transaction (Either StoreError UpsertReport)
upsertConversationTx accountUid mbRawFk now normConv = do
  let conv = normConv.ncConversation
  mbExistingUid <-
    Tx.statement (accountUid, conv.ccVendorThreadId) St.selectConvUidForUpdateStmt
  eiMbExisting <-
    case mbExistingUid of
      Nothing -> pure (Right Nothing)
      Just existingUid -> fmap Just <$> loadConversationByUidTx existingUid
  case eiMbExisting of
    Left err -> do
      Tx.condemn
      pure (Left err)
    Right mbExisting ->
      case planConversationDelta mbExisting normConv of
        DeltaInsertNew nc -> do
          let c = nc.ncConversation
          (convUid, convEid) <-
            Tx.statement
              ( accountUid
              , vendorSlug c.ccVendor
              , c.ccVendorThreadId
              , c.ccSourceUrl
              , c.ccTitle
              , c.ccRemoteCreatedAt
              , c.ccRemoteUpdatedAt
              , c.ccActiveLeafVendorId
              , nc.ncContentSha256.unDigest256
              , nc.ncMessageCount
              , c.ccConversationMeta
              , mbRawFk
              )
              St.insertConversationStmt
          insertNormalizedMessagesTx convUid mbRawFk nc.ncMessages
          pure . Right $
            UpsertReport
              { urConversationUid = convUid
              , urConversationEid = convEid
              , urOutcome = ConvInserted
              , urKeptPrefixCount = 0
              , urInsertedMessages = nc.ncMessageCount
              , urArchivedMessages = 0
              , urTotalMessages = nc.ncMessageCount
              , urContentSha256 = nc.ncContentSha256
              }

        DeltaTouchUnchanged existing nc -> do
          let c = nc.ncConversation
          Tx.statement
            ( existing.pcUid
            , c.ccSourceUrl
            , c.ccRemoteUpdatedAt
            , mbRawFk
            , now
            )
            St.touchConversationSyncedStmt
          backfillRemoteTimesTx existing nc
          pure . Right $
            UpsertReport
              { urConversationUid = existing.pcUid
              , urConversationEid = existing.pcEid
              , urOutcome = ConvUnchanged
              , urKeptPrefixCount = existing.pcMessageCount
              , urInsertedMessages = 0
              , urArchivedMessages = 0
              , urTotalMessages = existing.pcMessageCount
              , urContentSha256 = existing.pcContentSha256
              }

        DeltaUpdateSequence plan -> do
          let ex = plan.uspExisting
              nc = plan.uspIncoming
              c = nc.ncConversation
          _ <-
            Tx.statement
              ( ex.pcUid
              , ex.pcConversation.ccTitle
              , ex.pcConversation.ccRemoteUpdatedAt
              , ex.pcConversation.ccActiveLeafVendorId
              , ex.pcContentSha256.unDigest256
              , ex.pcMessageCount
              , ex.pcLatestRawFk
              )
              St.insertConversationPreviousStmt

          forM_ plan.uspArchiveTail $ \arch -> do
            let pm = arch.ampSource
                m = pm.pmMessage
            prevUid <-
              Tx.statement
                ( ex.pcUid
                , pm.pmEid
                , pm.pmSeqNo
                , m.cmVendorMsgId
                , m.cmVendorParentId
                , messageRoleToText m.cmRole
                , m.cmAuthorName
                , m.cmRemoteCreatedAt
                , m.cmRemoteUpdatedAt
                , m.cmIsComplete
                , pm.pmSha256.unDigest256
                , archiveReasonToText arch.ampReason
                )
                St.insertMessagePreviousCoreStmt
            Tx.statement
              ( prevUid
              , m.cmVendorMeta
              , arch.ampArchivedBlocks
              , pm.pmRawObjectFk
              )
              St.updateMessagePreviousPayloadStmt

          whenTailPresent plan.uspArchiveTail $
            Tx.statement (ex.pcUid, plan.uspKeptPrefixLen) St.deleteMessagesFromSeqStmt

          insertNormalizedMessagesTx ex.pcUid mbRawFk plan.uspInsertTail

          Tx.statement
            ( ex.pcUid
            , c.ccSourceUrl
            , c.ccTitle
            , c.ccRemoteUpdatedAt
            , c.ccActiveLeafVendorId
            , nc.ncContentSha256.unDigest256
            , nc.ncMessageCount
            , c.ccConversationMeta
            , mbRawFk
            , now
            )
            St.updateConversationHeaderStmt
          backfillRemoteTimesTx ex nc

          pure . Right $
            UpsertReport
              { urConversationUid = ex.pcUid
              , urConversationEid = ex.pcEid
              , urOutcome = ConvUpdated
              , urKeptPrefixCount = plan.uspKeptPrefixLen
              , urInsertedMessages = fromIntegral (length plan.uspInsertTail)
              , urArchivedMessages = fromIntegral (length plan.uspArchiveTail)
              , urTotalMessages = nc.ncMessageCount
              , urContentSha256 = nc.ncContentSha256
              }
  where
    whenTailPresent [] _ = pure ()
    whenTailPresent (_ : _) act = act

backfillRemoteTimesTx :: PersistedConversation -> NormalizedConversation -> Tx.Transaction ()
backfillRemoteTimesTx existing nc = do
  let c = nc.ncConversation
      oldC = existing.pcConversation
      convTimesDiffer =
        (c.ccRemoteCreatedAt /= Nothing && c.ccRemoteCreatedAt /= oldC.ccRemoteCreatedAt)
          || (c.ccRemoteUpdatedAt /= Nothing && c.ccRemoteUpdatedAt /= oldC.ccRemoteUpdatedAt)
  when convTimesDiffer $
    Tx.statement (existing.pcUid, c.ccRemoteCreatedAt, c.ccRemoteUpdatedAt) St.updateConversationRemoteTimesStmt
  forM_ (zip existing.pcMessages nc.ncMessages) $ \(pm, nm) -> do
    let m = nm.nmMessage
        oldM = pm.pmMessage
        msgTimesDiffer =
          (m.cmRemoteCreatedAt /= Nothing && m.cmRemoteCreatedAt /= oldM.cmRemoteCreatedAt)
            || (m.cmRemoteUpdatedAt /= Nothing && m.cmRemoteUpdatedAt /= oldM.cmRemoteUpdatedAt)
    when msgTimesDiffer $
      Tx.statement (pm.pmUid, m.cmRemoteCreatedAt, m.cmRemoteUpdatedAt) St.updateMessageRemoteTimesStmt

insertNormalizedMessagesTx ::
  Int64 ->
  Maybe Int64 ->
  [NormalizedMessage] ->
  Tx.Transaction ()
insertNormalizedMessagesTx convUid mbRawFk normMsgs =
  forM_ normMsgs $ \nm -> do
    let m = nm.nmMessage
    (msgUid, _) <-
      Tx.statement
        ( convUid
        , nm.nmSeqNo
        , m.cmVendorMsgId
        , m.cmVendorParentId
        , messageRoleToText m.cmRole
        , m.cmAuthorName
        , m.cmRemoteCreatedAt
        , m.cmRemoteUpdatedAt
        , m.cmIsComplete
        , nm.nmSha256.unDigest256
        , m.cmVendorMeta
        , mbRawFk
        )
        St.insertMessageStmt
    forM_ nm.nmBlocks $ \nb -> do
      let b = nb.nbBlock
      _ <-
        Tx.statement
          ( msgUid
          , nb.nbBlockSeq
          , blockKindToText b.cbKind
          , b.cbLanguage
          , b.cbTitle
          , b.cbBodyText
          , b.cbStructuredPayload
          , nb.nbSha256.unDigest256
          )
          St.insertMessageBlockStmt
      pure ()

loadConversation ::
  Pool ->
  Int64 ->
  Text ->
  IO (Either StoreError (Maybe PersistedConversation))
loadConversation pool accountUid vendorThreadId = do
  eiRes <-
    use pool $
      Txs.transaction Txs.RepeatableRead Txs.Read $ do
        mbUid <- Tx.statement (accountUid, T.strip vendorThreadId) St.selectConvUidReadStmt
        case mbUid of
          Nothing -> pure (Right Nothing)
          Just uid -> fmap Just <$> loadConversationByUidTx uid
  pure $ case eiRes of
    Left uErr -> Left (fromUsage uErr)
    Right inner -> inner

loadConversationByUid ::
  Pool ->
  Int64 ->
  IO (Either StoreError (Maybe PersistedConversation))
loadConversationByUid pool convUid = do
  eiRes <-
    use pool $
      Txs.transaction Txs.RepeatableRead Txs.Read $ do
        mbCore <- Tx.statement convUid St.selectConvCoreByUidStmt
        case mbCore of
          Nothing -> pure (Right Nothing)
          Just _ -> fmap Just <$> loadConversationByUidTx convUid
  pure $ case eiRes of
    Left uErr -> Left (fromUsage uErr)
    Right inner -> inner

loadConversationByUidTx :: Int64 -> Tx.Transaction (Either StoreError PersistedConversation)
loadConversationByUidTx convUid = do
  mbCore <- Tx.statement convUid St.selectConvCoreByUidStmt
  mbMeta <- Tx.statement convUid St.selectConvMetaByUidStmt
  case (mbCore, mbMeta) of
    (Just core, Just meta) -> do
      msgCores <- V.toList <$> Tx.statement convUid St.selectMessagesCoreByConvStmt
      msgMetas <- V.toList <$> Tx.statement convUid St.selectMessagesMetaByConvStmt
      blkRows <- V.toList <$> Tx.statement convUid St.selectBlocksByConvStmt
      pure (assembleConversation core meta msgCores msgMetas blkRows)
    _ ->
      pure (Left (StoreNotFound ("chat.conversation uid=" <> T.pack (show convUid))))

assembleConversation ::
  St.ConvCoreTuple ->
  St.ConvMetaTuple ->
  [St.MsgCoreTuple] ->
  [St.MsgMetaTuple] ->
  [St.BlockTuple] ->
  Either StoreError PersistedConversation
assembleConversation
  (uid, eid, acctFk, vTxt, tid, srcUrl, title, mbCrAt, mbUpAt, mbLeaf, shaBytes)
  (msgCnt, convMeta, mbLatestRaw, firstIngAt, lastSyncAt)
  msgCores
  msgMetas
  blkRows = do
    vend <-
      case parseVendorId vTxt of
        Just v -> Right v
        Nothing -> Left (StoreDecodeError ("Unknown conversation vendor: " <> vTxt))
    convDigest <- decodeDigest32 "conversation.content_sha256" shaBytes
    decodedBlocksByMsg <- decodeAndGroupBlocks blkRows
    let metaByMsgUid =
          Map.fromList
            [ (mUid, (vMeta, mbRaw, ingAt))
            | (mUid, vMeta, mbRaw, ingAt) <- msgMetas
            ]
    persistedMsgs <-
      forM msgCores $
        \(mUid, mEid, seqNo, mbVMsgId, mbVParId, roleTxt, mbAuthor, mbMCr, mbMUp, isComp, mShaBytes) -> do
          role <-
            case parseMessageRole roleTxt of
              Just r -> Right r
              Nothing -> Left (StoreDecodeError ("Unknown message.role: " <> roleTxt))
          mDigest <- decodeDigest32 "message.msg_sha256" mShaBytes
          (vMeta, mbRaw, ingAt) <-
            case Map.lookup mUid metaByMsgUid of
              Just found -> Right found
              Nothing ->
                Left (StoreDecodeError ("Missing metadata row for message uid=" <> T.pack (show mUid)))
          let pBlocks = Map.findWithDefault [] mUid decodedBlocksByMsg
              cMsg =
                CanonicalMessage
                  { cmVendorMsgId = mbVMsgId
                  , cmVendorParentId = mbVParId
                  , cmRole = role
                  , cmAuthorName = mbAuthor
                  , cmRemoteCreatedAt = mbMCr
                  , cmRemoteUpdatedAt = mbMUp
                  , cmIsComplete = isComp
                  , cmBlocks = map (.pbBlock) pBlocks
                  , cmVendorMeta = vMeta
                  }
          Right
            PersistedMessage
              { pmUid = mUid
              , pmEid = mEid
              , pmSeqNo = seqNo
              , pmMessage = cMsg
              , pmBlocks = pBlocks
              , pmSha256 = mDigest
              , pmRawObjectFk = mbRaw
              , pmIngestedAt = ingAt
              }

    let cConv =
          CanonicalConversation
            { ccVendor = vend
            , ccVendorThreadId = tid
            , ccSourceUrl = srcUrl
            , ccTitle = title
            , ccRemoteCreatedAt = mbCrAt
            , ccRemoteUpdatedAt = mbUpAt
            , ccActiveLeafVendorId = mbLeaf
            , ccMessages = map (.pmMessage) persistedMsgs
            , ccConversationMeta = convMeta
            }
    Right
      PersistedConversation
        { pcUid = uid
        , pcEid = eid
        , pcAccountUid = acctFk
        , pcConversation = cConv
        , pcMessages = persistedMsgs
        , pcMessageCount = msgCnt
        , pcContentSha256 = convDigest
        , pcLatestRawFk = mbLatestRaw
        , pcFirstIngestedAt = firstIngAt
        , pcLastSyncedAt = lastSyncAt
        }

decodeAndGroupBlocks ::
  [St.BlockTuple] ->
  Either StoreError (Map.Map Int64 [PersistedBlock])
decodeAndGroupBlocks rows = do
  pairs <-
    forM rows $ \(bUid, bEid, msgFk, bSeq, kindTxt, mbLang, mbTitle, bodyTxt, payload, bSha) -> do
      bKind <-
        case parseBlockKind kindTxt of
          Just k -> Right k
          Nothing -> Left (StoreDecodeError ("Unknown message_block.block_kind: " <> kindTxt))
      bDigest <- decodeDigest32 "message_block.block_sha256" bSha
      let cb =
            CanonicalBlock
              { cbKind = bKind
              , cbLanguage = mbLang
              , cbTitle = mbTitle
              , cbBodyText = bodyTxt
              , cbStructuredPayload = payload
              }
          pb =
            PersistedBlock
              { pbUid = bUid
              , pbEid = bEid
              , pbBlockSeq = bSeq
              , pbBlock = cb
              , pbSha256 = bDigest
              }
      Right (msgFk, pb)
  let revMap =
        foldr
          (\(msgFk, pb) acc -> Map.insertWith (flip (<>)) msgFk [pb] acc)
          Map.empty
          (reverse pairs)
  Right revMap

listKnownThreadIdsByAccount :: Pool -> Int64 -> IO (Either StoreError (Set Text))
listKnownThreadIdsByAccount pool accountUid = do
  eiVec <- use pool (Ses.statement accountUid St.selectKnownThreadIdsByAccountStmt)
  pure $ case eiVec of
    Left uErr -> Left (fromUsage uErr)
    Right vec -> Right (Set.fromList (V.toList vec))

listKnownThreadWatermarksByAccount :: Pool -> Int64 -> IO (Either StoreError (Map.Map Text (Maybe UTCTime)))
listKnownThreadWatermarksByAccount pool accountUid = do
  eiVec <- use pool (Ses.statement accountUid St.selectKnownThreadWatermarksByAccountStmt)
  pure $ case eiVec of
    Left uErr -> Left (fromUsage uErr)
    Right vec -> Right (Map.fromList (V.toList vec))

listConversationOverviews ::
  Pool ->
  Maybe Int64 ->
  IO (Either StoreError [ConversationOverviewRow])
listConversationOverviews pool mbAccountUid = do
  eiVec <-
    use pool $
      case mbAccountUid of
        Nothing -> Ses.statement () St.selectConversationOverviewsStmt
        Just acctUid -> Ses.statement acctUid St.selectConversationOverviewsByAccountStmt
  pure $ case eiVec of
    Left uErr -> Left (fromUsage uErr)
    Right vec -> traverse decodeOverviewRow (V.toList vec)
  where
    decodeOverviewRow (cUid, cEid, aUid, aLbl, vTxt, tid, ttl, url, mCnt, shaHex, syncAt) =
      case parseVendorId vTxt of
        Nothing -> Left (StoreDecodeError ("Unknown overview vendor: " <> vTxt))
        Just vend ->
          Right
            ConversationOverviewRow
              { corConversationUid = cUid
              , corConversationEid = cEid
              , corAccountUid = aUid
              , corAccountLabel = aLbl
              , corVendor = vend
              , corVendorThreadId = tid
              , corTitle = ttl
              , corSourceUrl = url
              , corMessageCount = mCnt
              , corContentSha256Hex = shaHex
              , corLastSyncedAt = syncAt
              }

listMessageRevisions ::
  Pool ->
  Int64 ->
  IO (Either StoreError [MessageRevisionRow])
listMessageRevisions pool convUid = do
  eiVec <- use pool (Ses.statement convUid St.selectMessagePreviousByConvStmt)
  pure $ case eiVec of
    Left uErr -> Left (fromUsage uErr)
    Right vec -> traverse decodeRevRow (V.toList vec)
  where
    decodeRevRow (uid, priorEid, seqNo, mbVid, roleTxt, wasComp, shaBytes, blocksVal, reasonTxt, supAt) = do
      role <-
        case parseMessageRole roleTxt of
          Just r -> Right r
          Nothing -> Left (StoreDecodeError ("Unknown message_previous.role: " <> roleTxt))
      reason <-
        case parseArchiveReason reasonTxt of
          Just ar -> Right ar
          Nothing -> Left (StoreDecodeError ("Unknown message_previous.archive_reason: " <> reasonTxt))
      digest <- decodeDigest32 "message_previous.msg_sha256" shaBytes
      Right
        MessageRevisionRow
          { mrrUid = uid
          , mrrPriorMessageEid = priorEid
          , mrrPriorSeqNo = seqNo
          , mrrVendorMsgId = mbVid
          , mrrRole = role
          , mrrWasComplete = wasComp
          , mrrMsgSha256 = digest
          , mrrArchivedBlocks = blocksVal
          , mrrArchiveReason = reason
          , mrrSupersededAt = supAt
          }

countConversationHeaderRevisions :: Pool -> Int64 -> IO (Either StoreError Int64)
countConversationHeaderRevisions pool convUid = do
  eiCnt <- use pool (Ses.statement convUid St.countConversationPreviousStmt)
  pure $ either (Left . fromUsage) Right eiCnt

decodeDigest32 :: Text -> BS.ByteString -> Either StoreError Digest256
decodeDigest32 label bs
  | BS.length bs /= 32 =
      Left
        ( StoreDecodeError
            ( label
                <> " expected 32 bytes, got "
                <> T.pack (show (BS.length bs))
            )
        )
  | otherwise = Right (Digest256 bs)

fromUsage :: UsageError -> StoreError
fromUsage = StoreUsageError . T.pack . show
