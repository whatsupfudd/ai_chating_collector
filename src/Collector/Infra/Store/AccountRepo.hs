module Collector.Infra.Store.AccountRepo
  ( validateAccountSpec
  , upsertAccount
  , getAccountByUid
  , resolveAccountSelector
  , listAccounts
  , listDueAccounts
  , setAccountEnabled
  , setAccountLocator
  , resetAccountAuth
  , recordAccountPollOk
  , recordAccountPollFailure
  , deleteAccount
  , startSyncRun
  , finishSyncRun
  , listSyncRunsByAccount
  ) where

import Collector.Core.Model
  ( AccountAuthState (..)
  , ChatAccountRow (..)
  , ChatAccountSpec (..)
  , SyncRunOutcome (..)
  , accountAuthStateToText
  , parseAccountAuthState
  , parseSyncRunOutcome
  , syncRunOutcomeToText
  )
import Collector.Core.Types (parseVendorId, vendorSlug)
import Collector.Infra.Store.DeltaPlan (isAccountDue)
import qualified Collector.Infra.Store.Statements as St
import Collector.Infra.Store.Types
  ( StoreError (..)
  , SyncRunCounts (..)
  , SyncRunRow (..)
  )
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Hasql.Pool (Pool, UsageError, use)
import qualified Hasql.Session as Ses
import qualified Hasql.Transaction as Tx
import qualified Hasql.Transaction.Sessions as Txs
import Text.Read (readMaybe)

validateAccountSpec :: ChatAccountSpec -> Either StoreError ChatAccountSpec
validateAccountSpec spec
  | T.null (T.strip spec.casLabel) =
      Left (StoreValidationError "Account label must not be empty")
  | T.null (T.strip spec.casProfileLocator) =
      Left (StoreValidationError "Account profile_locator must not be empty")
  | T.null (T.strip spec.casEntryUrl) =
      Left (StoreValidationError "Account entry_url must not be empty")
  | spec.casPollIntervalSec <= 0 =
      Left (StoreValidationError "Account poll_interval_sec must be > 0")
  | spec.casTopKRecent <= 0 =
      Left (StoreValidationError "Account top_k_recent must be > 0")
  | otherwise =
      let domSel =
            if T.null (T.strip spec.casDomSelector)
              then "main, #rcnt, body"
              else T.strip spec.casDomSelector
       in Right
            spec
              { casLabel = T.strip spec.casLabel
              , casProfileLocator = T.strip spec.casProfileLocator
              , casEntryUrl = T.strip spec.casEntryUrl
              , casDomSelector = domSel
              }

upsertAccount :: Pool -> ChatAccountSpec -> IO (Either StoreError ChatAccountRow)
upsertAccount pool rawSpec =
  case validateAccountSpec rawSpec of
    Left err -> pure (Left err)
    Right spec -> do
      let vSlug = vendorSlug spec.casVendor
          initialAuth =
            if spec.casEnabled
              then accountAuthStateToText AcctAuthUnknown
              else accountAuthStateToText AcctAuthDisabled
      eiUid <-
        runWriteTx pool $ do
          mbExisting <- Tx.statement (vSlug, spec.casLabel) St.selectAccountUidByVendorLabelStmt
          case mbExisting of
            Nothing -> do
              (uid, _) <-
                Tx.statement
                  ( vSlug
                  , spec.casLabel
                  , spec.casProfileLocator
                  , spec.casEntryUrl
                  , spec.casWirePattern
                  , spec.casDomSelector
                  , spec.casPollIntervalSec
                  , spec.casTopKRecent
                  , spec.casEnabled
                  , initialAuth
                  , spec.casAccountMeta
                  )
                  St.insertAccountNewStmt
              pure uid
            Just existingUid -> do
              _ <-
                Tx.statement
                  ( existingUid
                  , spec.casProfileLocator
                  , spec.casEntryUrl
                  , spec.casWirePattern
                  , spec.casDomSelector
                  , spec.casPollIntervalSec
                  , spec.casTopKRecent
                  , spec.casEnabled
                  , spec.casAccountMeta
                  )
                  St.updateAccountSpecStmt
              pure existingUid
      case eiUid of
        Left err -> pure (Left err)
        Right uid -> requireAccountByUid pool uid

getAccountByUid :: Pool -> Int64 -> IO (Either StoreError (Maybe ChatAccountRow))
getAccountByUid pool uid = do
  eiPair <-
    use pool $ do
      mbCore <- Ses.statement uid St.selectAccountCoreByUidStmt
      mbAudit <- Ses.statement uid St.selectAccountAuditByUidStmt
      pure (mbCore, mbAudit)
  pure $ case eiPair of
    Left uErr -> Left (fromUsage uErr)
    Right (Just core, Just audit) -> Just <$> decodeAccountRow core audit
    Right _ -> Right Nothing

requireAccountByUid :: Pool -> Int64 -> IO (Either StoreError ChatAccountRow)
requireAccountByUid pool uid = do
  eiMb <- getAccountByUid pool uid
  pure $ case eiMb of
    Left err -> Left err
    Right Nothing -> Left (StoreNotFound ("chat.account uid=" <> T.pack (show uid)))
    Right (Just row) -> Right row

-- | Resolve an account selector accepting numeric @uid@, @eid@ UUID,
-- @vendor:label@, or unique @label@.
resolveAccountSelector :: Pool -> Text -> IO (Either StoreError ChatAccountRow)
resolveAccountSelector pool rawSel = do
  let sel = T.strip rawSel
  if T.null sel
    then pure (Left (StoreValidationError "Empty account selector"))
    else case readMaybe (T.unpack sel) :: Maybe Int64 of
      Just uid -> requireAccountByUid pool uid
      Nothing ->
        case UUID.fromText sel of
          Just eid -> do
            eiUid <- use pool (Ses.statement eid St.selectAccountUidByEidStmt)
            case eiUid of
              Left uErr -> pure (Left (fromUsage uErr))
              Right Nothing -> pure (Left (StoreNotFound ("No account with UUID " <> sel)))
              Right (Just uid) -> requireAccountByUid pool uid
          Nothing ->
            case breakVendorLabel sel of
              Just (vSlug, lbl) -> do
                eiUid <- use pool (Ses.statement (vSlug, lbl) St.selectAccountUidByVendorLabelStmt)
                case eiUid of
                  Left uErr -> pure (Left (fromUsage uErr))
                  Right Nothing ->
                    pure (Left (StoreNotFound ("No account matching " <> vSlug <> ":" <> lbl)))
                  Right (Just uid) -> requireAccountByUid pool uid
              Nothing -> do
                eiVec <- use pool (Ses.statement sel St.selectAccountUidsByLabelStmt)
                case eiVec of
                  Left uErr -> pure (Left (fromUsage uErr))
                  Right vec ->
                    case V.toList vec of
                      [] -> pure (Left (StoreNotFound ("No account with label '" <> sel <> "'")))
                      [singleUid] -> requireAccountByUid pool singleUid
                      manyUids ->
                        pure
                          ( Left
                              ( StoreConflict
                                  ( "Ambiguous account label '"
                                      <> sel
                                      <> "' matches uids "
                                      <> T.pack (show manyUids)
                                      <> "; qualify as <vendor>:<label> or pass uid/UUID."
                                  )
                              )
                          )
  where
    breakVendorLabel :: Text -> Maybe (Text, Text)
    breakVendorLabel txt =
      let (lhs, rhsWithColon) = T.breakOn ":" txt
       in case T.stripPrefix ":" rhsWithColon of
            Nothing -> Nothing
            Just rhs ->
              case parseVendorId lhs of
                Just v | not (T.null (T.strip rhs)) -> Just (vendorSlug v, T.strip rhs)
                _ -> Nothing

listAccounts :: Pool -> IO (Either StoreError [ChatAccountRow])
listAccounts pool = do
  eiVecs <-
    use pool $ do
      cores <- Ses.statement () St.selectAccountsCoreStmt
      audits <- Ses.statement () St.selectAccountsAuditStmt
      pure (V.toList cores, V.toList audits)
  pure $ case eiVecs of
    Left uErr -> Left (fromUsage uErr)
    Right (cores, audits) ->
      let auditMap =
            Map.fromList
              [ (uid, a)
              | a@(uid, _, _, _, _, _, _) <- audits
              ]
       in traverse
            ( \c@(uid, _, _, _, _, _, _, _, _, _, _, _) ->
                case Map.lookup uid auditMap of
                  Nothing -> Left (StoreDecodeError ("Missing audit projection for account uid=" <> T.pack (show uid)))
                  Just a -> decodeAccountRow c a
            )
            cores

listDueAccounts :: Pool -> UTCTime -> IO (Either StoreError [ChatAccountRow])
listDueAccounts pool now = do
  eiAll <- listAccounts pool
  pure (fmap (filter (isAccountDue now)) eiAll)

setAccountEnabled :: Pool -> Int64 -> Bool -> IO (Either StoreError ChatAccountRow)
setAccountEnabled pool uid enabledFlag = do
  let nextAuth =
        if enabledFlag
          then accountAuthStateToText AcctAuthUnknown
          else accountAuthStateToText AcctAuthDisabled
  eiRes <- use pool (Ses.statement (uid, enabledFlag, nextAuth) St.updateAccountEnabledStmt)
  case eiRes of
    Left uErr -> pure (Left (fromUsage uErr))
    Right () -> requireAccountByUid pool uid

setAccountLocator :: Pool -> Int64 -> Text -> IO (Either StoreError ChatAccountRow)
setAccountLocator pool uid rawLocator =
  let loc = T.strip rawLocator
   in if T.null loc
        then pure (Left (StoreValidationError "profile_locator must not be empty"))
        else do
          eiRes <- use pool (Ses.statement (uid, loc) St.updateAccountLocatorStmt)
          case eiRes of
            Left uErr -> pure (Left (fromUsage uErr))
            Right () -> requireAccountByUid pool uid

resetAccountAuth :: Pool -> Int64 -> IO (Either StoreError ChatAccountRow)
resetAccountAuth pool uid = do
  eiRes <- use pool (Ses.statement uid St.resetAccountAuthStmt)
  case eiRes of
    Left uErr -> pure (Left (fromUsage uErr))
    Right () -> requireAccountByUid pool uid

recordAccountPollOk :: Pool -> Int64 -> UTCTime -> IO (Either StoreError ())
recordAccountPollOk pool uid polledAt = do
  eiRes <- use pool (Ses.statement (uid, polledAt) St.recordAccountPollOkStmt)
  pure $ either (Left . fromUsage) Right eiRes

recordAccountPollFailure ::
  Pool ->
  Int64 ->
  AccountAuthState ->
  Text ->
  UTCTime ->
  IO (Either StoreError ())
recordAccountPollFailure pool uid authState errMsg polledAt = do
  let authTxt = accountAuthStateToText authState
  eiRes <- use pool (Ses.statement (uid, authTxt, errMsg, polledAt) St.recordAccountPollFailStmt)
  pure $ either (Left . fromUsage) Right eiRes

deleteAccount :: Pool -> Int64 -> IO (Either StoreError ())
deleteAccount pool uid = do
  eiRes <- use pool (Ses.statement uid St.deleteAccountByUidStmt)
  pure $ either (Left . fromUsage) Right eiRes

-- ----------------------------------------------------------------------------
-- Sync Run Telemetry ('chat.sync_run')
-- ----------------------------------------------------------------------------

startSyncRun :: Pool -> Int64 -> UTCTime -> IO (Either StoreError Int64)
startSyncRun pool accountUid startedAt = do
  eiUid <- use pool (Ses.statement (accountUid, startedAt) St.insertSyncRunStartStmt)
  pure $ either (Left . fromUsage) Right eiUid

finishSyncRun ::
  Pool ->
  Int64 ->
  UTCTime ->
  SyncRunOutcome ->
  SyncRunCounts ->
  Maybe Text ->
  IO (Either StoreError ())
finishSyncRun pool runUid finishedAt outcome counts mbError = do
  let outTxt = syncRunOutcomeToText outcome
  eiRes <-
    use
      pool
      ( Ses.statement
          ( runUid
          , finishedAt
          , outTxt
          , max 0 counts.srcDiscovered
          , max 0 counts.srcSkipped
          , max 0 counts.srcInserted
          , max 0 counts.srcUpdated
          , mbError
          )
          St.finishSyncRunStmt
      )
  pure $ either (Left . fromUsage) Right eiRes

listSyncRunsByAccount :: Pool -> Int64 -> Int -> IO (Either StoreError [SyncRunRow])
listSyncRunsByAccount pool accountUid maxRows = do
  eiVec <- use pool (Ses.statement accountUid St.selectSyncRunsByAccountStmt)
  pure $ case eiVec of
    Left uErr -> Left (fromUsage uErr)
    Right vec -> traverse decodeSyncRunRow (take (max 1 maxRows) (V.toList vec))

-- ----------------------------------------------------------------------------
-- Internal Decoders & Transaction Helpers
-- ----------------------------------------------------------------------------

decodeAccountRow :: St.AccountCoreTuple -> St.AccountAuditTuple -> Either StoreError ChatAccountRow
decodeAccountRow
  (uid, eid, vTxt, lbl, loc, url, mbWire, domSel, pollSec, topK, en, authTxt)
  (_, metaVal, mbPolled, mbSucc, mbErr, cAt, uAt) = do
    vend <-
      case parseVendorId vTxt of
        Just v -> Right v
        Nothing -> Left (StoreDecodeError ("Unknown account vendor: " <> vTxt))
    authSt <-
      case parseAccountAuthState authTxt of
        Just st -> Right st
        Nothing -> Left (StoreDecodeError ("Unknown account auth_status: " <> authTxt))
    Right
      ChatAccountRow
        { carUid = uid
        , carEid = eid
        , carVendor = vend
        , carLabel = lbl
        , carProfileLocator = loc
        , carEntryUrl = url
        , carWirePattern = mbWire
        , carDomSelector = domSel
        , carPollIntervalSec = pollSec
        , carTopKRecent = topK
        , carEnabled = en
        , carAuthStatus = authSt
        , carAccountMeta = metaVal
        , carLastPolledAt = mbPolled
        , carLastSucceededAt = mbSucc
        , carLastError = mbErr
        , carCreatedAt = cAt
        , carUpdatedAt = uAt
        }

decodeSyncRunRow :: St.SyncRunTuple -> Either StoreError SyncRunRow
decodeSyncRunRow (uid, acctFk, stAt, mbFinAt, outTxt, disc, skip, ins, upd, mbErr) =
  case parseSyncRunOutcome outTxt of
    Nothing -> Left (StoreDecodeError ("Unknown sync_run outcome: " <> outTxt))
    Just out ->
      Right
        SyncRunRow
          { srrUid = uid
          , srrAccountUid = acctFk
          , srrStartedAt = stAt
          , srrFinishedAt = mbFinAt
          , srrOutcome = out
          , srrCounts =
              SyncRunCounts
                { srcDiscovered = disc
                , srcSkipped = skip
                , srcInserted = ins
                , srcUpdated = upd
                }
          , srrErrorDetail = mbErr
          }

runWriteTx :: Pool -> Tx.Transaction a -> IO (Either StoreError a)
runWriteTx pool tx = do
  eiRes <- use pool (Txs.transaction Txs.ReadCommitted Txs.Write tx)
  pure $ either (Left . fromUsage) Right eiRes

fromUsage :: UsageError -> StoreError
fromUsage = StoreUsageError . T.pack . show
