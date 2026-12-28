{-# LANGUAGE QuasiQuotes #-}

module Collector.Infra.Store.Statements
  ( AccountCoreTuple
  , AccountAuditTuple
  , RawObjectTuple
  , SyncRunTuple
  , ConvCoreTuple
  , ConvMetaTuple
  , ConvOverviewTuple
  , MsgCoreTuple
  , MsgMetaTuple
  , BlockTuple
  , MsgPrevTuple
  , selectAccountUidByVendorLabelStmt
  , selectAccountUidByEidStmt
  , selectAccountUidsByLabelStmt
  , insertAccountNewStmt
  , updateAccountSpecStmt
  , selectAccountsCoreStmt
  , selectAccountsAuditStmt
  , selectAccountCoreByUidStmt
  , selectAccountAuditByUidStmt
  , updateAccountEnabledStmt
  , updateAccountLocatorStmt
  , resetAccountAuthStmt
  , recordAccountPollOkStmt
  , recordAccountPollFailStmt
  , deleteAccountByUidStmt
  , selectRawUidByAccountNullThreadShaStmt
  , selectRawUidByAccountThreadShaStmt
  , selectRawUidByBucketKeyStmt
  , insertRawObjectStmt
  , selectRawObjectByUidStmt
  , insertSyncRunStartStmt
  , finishSyncRunStmt
  , selectSyncRunsByAccountStmt
  , selectConvUidForUpdateStmt
  , selectConvUidReadStmt
  , selectConvCoreByUidStmt
  , selectConvMetaByUidStmt
  , insertConversationStmt
  , touchConversationSyncedStmt
  , updateConversationRemoteTimesStmt
  , updateConversationHeaderStmt
  , insertConversationPreviousStmt
  , countConversationPreviousStmt
  , selectKnownThreadIdsByAccountStmt
  , selectKnownThreadWatermarksByAccountStmt
  , selectConversationOverviewsStmt
  , selectConversationOverviewsByAccountStmt
  , selectMessagesCoreByConvStmt
  , selectMessagesMetaByConvStmt
  , selectBlocksByConvStmt
  , insertMessageStmt
  , updateMessageRemoteTimesStmt
  , insertMessageBlockStmt
  , deleteMessagesFromSeqStmt
  , insertMessagePreviousCoreStmt
  , updateMessagePreviousPayloadStmt
  , selectMessagePreviousByConvStmt
  ) where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.Int (Int32, Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Data.Vector (Vector)
import Hasql.Statement (Statement)
import qualified Hasql.TH as TH

-- All statement parameter and result tuples are capped at <= 12 elements to
-- remain well within Haskell2010 base tuple instances and hasql-th limits.

type AccountCoreTuple =
  ( Int64
  , UUID
  , Text
  , Text
  , Text
  , Text
  , Maybe Text
  , Text
  , Int32
  , Int32
  , Bool
  , Text
  )

type AccountAuditTuple =
  ( Int64
  , Value
  , Maybe UTCTime
  , Maybe UTCTime
  , Maybe Text
  , UTCTime
  , UTCTime
  )

type RawObjectTuple =
  ( Int64
  , UUID
  , Int64
  , Maybe Text
  , Text
  , Text
  , Text
  , Text
  , ByteString
  , Int64
  , UTCTime
  )

type SyncRunTuple =
  ( Int64
  , Int64
  , UTCTime
  , Maybe UTCTime
  , Text
  , Int32
  , Int32
  , Int32
  , Int32
  , Maybe Text
  )

type ConvCoreTuple =
  ( Int64
  , UUID
  , Int64
  , Text
  , Text
  , Text
  , Text
  , Maybe UTCTime
  , Maybe UTCTime
  , Maybe Text
  , ByteString
  )

type ConvMetaTuple =
  ( Int32
  , Value
  , Maybe Int64
  , UTCTime
  , UTCTime
  )

type ConvOverviewTuple =
  ( Int64
  , UUID
  , Int64
  , Text
  , Text
  , Text
  , Text
  , Text
  , Int32
  , Text
  , UTCTime
  )

type MsgCoreTuple =
  ( Int64
  , UUID
  , Int32
  , Maybe Text
  , Maybe Text
  , Text
  , Maybe Text
  , Maybe UTCTime
  , Maybe UTCTime
  , Bool
  , ByteString
  )

type MsgMetaTuple =
  ( Int64
  , Value
  , Maybe Int64
  , UTCTime
  )

type BlockTuple =
  ( Int64
  , UUID
  , Int64
  , Int32
  , Text
  , Maybe Text
  , Maybe Text
  , Text
  , Value
  , ByteString
  )

type MsgPrevTuple =
  ( Int64
  , UUID
  , Int32
  , Maybe Text
  , Text
  , Bool
  , ByteString
  , Value
  , Text
  , UTCTime
  )

-- ----------------------------------------------------------------------------
-- 1. chat.account Statements
-- ----------------------------------------------------------------------------

selectAccountUidByVendorLabelStmt :: Statement (Text, Text) (Maybe Int64)
selectAccountUidByVendorLabelStmt =
  [TH.maybeStatement|
    select
      a.uid :: int8
    from chat.account a
    where a.vendor = $1 :: text
      and a.label = $2 :: text
  |]

selectAccountUidByEidStmt :: Statement UUID (Maybe Int64)
selectAccountUidByEidStmt =
  [TH.maybeStatement|
    select
      a.uid :: int8
    from chat.account a
    where a.eid = $1 :: uuid
  |]

selectAccountUidsByLabelStmt :: Statement Text (Vector Int64)
selectAccountUidsByLabelStmt =
  [TH.vectorStatement|
    select
      a.uid :: int8
    from chat.account a
    where a.label = $1 :: text
    order by a.uid
  |]

insertAccountNewStmt ::
  Statement
    (Text, Text, Text, Text, Maybe Text, Text, Int32, Int32, Bool, Text, Value)
    (Int64, UUID)
insertAccountNewStmt =
  [TH.singletonStatement|
    insert into chat.account
      ( vendor
      , label
      , profile_locator
      , entry_url
      , wire_pattern
      , dom_selector
      , poll_interval_sec
      , top_k_recent
      , enabled
      , auth_status
      , account_meta
      )
    values
      ( $1 :: text
      , $2 :: text
      , $3 :: text
      , $4 :: text
      , $5 :: text?
      , $6 :: text
      , $7 :: int4
      , $8 :: int4
      , $9 :: bool
      , $10 :: text
      , $11 :: jsonb
      )
    returning
      uid :: int8,
      eid :: uuid
  |]

updateAccountSpecStmt ::
  Statement
    (Int64, Text, Text, Maybe Text, Text, Int32, Int32, Bool, Value)
    UUID
updateAccountSpecStmt =
  [TH.singletonStatement|
    update chat.account
    set
      profile_locator = $2 :: text,
      entry_url = $3 :: text,
      wire_pattern = $4 :: text?,
      dom_selector = $5 :: text,
      poll_interval_sec = $6 :: int4,
      top_k_recent = $7 :: int4,
      enabled = $8 :: bool,
      account_meta = $9 :: jsonb,
      updated_at = now()
    where uid = $1 :: int8
    returning eid :: uuid
  |]

selectAccountsCoreStmt :: Statement () (Vector AccountCoreTuple)
selectAccountsCoreStmt =
  [TH.vectorStatement|
    select
      a.uid :: int8,
      a.eid :: uuid,
      a.vendor :: text,
      a.label :: text,
      a.profile_locator :: text,
      a.entry_url :: text,
      a.wire_pattern :: text?,
      a.dom_selector :: text,
      a.poll_interval_sec :: int4,
      a.top_k_recent :: int4,
      a.enabled :: bool,
      a.auth_status :: text
    from chat.account a
    order by a.uid
  |]

selectAccountsAuditStmt :: Statement () (Vector AccountAuditTuple)
selectAccountsAuditStmt =
  [TH.vectorStatement|
    select
      a.uid :: int8,
      a.account_meta :: jsonb,
      a.last_polled_at :: timestamptz?,
      a.last_succeeded_at :: timestamptz?,
      a.last_error :: text?,
      a.created_at :: timestamptz,
      a.updated_at :: timestamptz
    from chat.account a
    order by a.uid
  |]

selectAccountCoreByUidStmt :: Statement Int64 (Maybe AccountCoreTuple)
selectAccountCoreByUidStmt =
  [TH.maybeStatement|
    select
      a.uid :: int8,
      a.eid :: uuid,
      a.vendor :: text,
      a.label :: text,
      a.profile_locator :: text,
      a.entry_url :: text,
      a.wire_pattern :: text?,
      a.dom_selector :: text,
      a.poll_interval_sec :: int4,
      a.top_k_recent :: int4,
      a.enabled :: bool,
      a.auth_status :: text
    from chat.account a
    where a.uid = $1 :: int8
  |]

selectAccountAuditByUidStmt :: Statement Int64 (Maybe AccountAuditTuple)
selectAccountAuditByUidStmt =
  [TH.maybeStatement|
    select
      a.uid :: int8,
      a.account_meta :: jsonb,
      a.last_polled_at :: timestamptz?,
      a.last_succeeded_at :: timestamptz?,
      a.last_error :: text?,
      a.created_at :: timestamptz,
      a.updated_at :: timestamptz
    from chat.account a
    where a.uid = $1 :: int8
  |]

updateAccountEnabledStmt :: Statement (Int64, Bool, Text) ()
updateAccountEnabledStmt =
  [TH.resultlessStatement|
    update chat.account
    set
      enabled = $2 :: bool,
      auth_status = $3 :: text,
      updated_at = now()
    where uid = $1 :: int8
  |]

updateAccountLocatorStmt :: Statement (Int64, Text) ()
updateAccountLocatorStmt =
  [TH.resultlessStatement|
    update chat.account
    set
      profile_locator = $2 :: text,
      updated_at = now()
    where uid = $1 :: int8
  |]

resetAccountAuthStmt :: Statement Int64 ()
resetAccountAuthStmt =
  [TH.resultlessStatement|
    update chat.account
    set
      auth_status = 'unknown',
      last_error = null,
      updated_at = now()
    where uid = $1 :: int8
  |]

recordAccountPollOkStmt :: Statement (Int64, UTCTime) ()
recordAccountPollOkStmt =
  [TH.resultlessStatement|
    update chat.account
    set
      auth_status = 'ok',
      last_polled_at = $2 :: timestamptz,
      last_succeeded_at = $2 :: timestamptz,
      last_error = null,
      updated_at = $2 :: timestamptz
    where uid = $1 :: int8
  |]

recordAccountPollFailStmt :: Statement (Int64, Text, Text, UTCTime) ()
recordAccountPollFailStmt =
  [TH.resultlessStatement|
    update chat.account
    set
      auth_status = $2 :: text,
      last_error = $3 :: text,
      last_polled_at = $4 :: timestamptz,
      updated_at = $4 :: timestamptz
    where uid = $1 :: int8
  |]

deleteAccountByUidStmt :: Statement Int64 ()
deleteAccountByUidStmt =
  [TH.resultlessStatement|
    delete from chat.account
    where uid = $1 :: int8
  |]

-- ----------------------------------------------------------------------------
-- 2. chat.raw_object Statements
-- ----------------------------------------------------------------------------

selectRawUidByAccountNullThreadShaStmt :: Statement (Int64, ByteString) (Maybe Int64)
selectRawUidByAccountNullThreadShaStmt =
  [TH.maybeStatement|
    select
      r.uid :: int8
    from chat.raw_object r
    where r.account_fk = $1 :: int8
      and r.vendor_thread_id is null
      and r.sha256 = $2 :: bytea
    order by r.uid desc
    limit 1
  |]

selectRawUidByAccountThreadShaStmt :: Statement (Int64, Text, ByteString) (Maybe Int64)
selectRawUidByAccountThreadShaStmt =
  [TH.maybeStatement|
    select
      r.uid :: int8
    from chat.raw_object r
    where r.account_fk = $1 :: int8
      and r.vendor_thread_id = $2 :: text
      and r.sha256 = $3 :: bytea
    order by r.uid desc
    limit 1
  |]

selectRawUidByBucketKeyStmt :: Statement (Text, Text) (Maybe Int64)
selectRawUidByBucketKeyStmt =
  [TH.maybeStatement|
    select
      r.uid :: int8
    from chat.raw_object r
    where r.s3_bucket = $1 :: text
      and r.s3_key = $2 :: text
  |]

insertRawObjectStmt ::
  Statement
    (Int64, Maybe Text, Text, Text, Text, Text, ByteString, Int64)
    Int64
insertRawObjectStmt =
  [TH.singletonStatement|
    insert into chat.raw_object
      ( account_fk
      , vendor_thread_id
      , capture_kind
      , content_type
      , s3_bucket
      , s3_key
      , sha256
      , byte_size
      )
    values
      ( $1 :: int8
      , $2 :: text?
      , $3 :: text
      , $4 :: text
      , $5 :: text
      , $6 :: text
      , $7 :: bytea
      , $8 :: int8
      )
    returning uid :: int8
  |]

selectRawObjectByUidStmt :: Statement Int64 (Maybe RawObjectTuple)
selectRawObjectByUidStmt =
  [TH.maybeStatement|
    select
      r.uid :: int8,
      r.eid :: uuid,
      r.account_fk :: int8,
      r.vendor_thread_id :: text?,
      r.capture_kind :: text,
      r.content_type :: text,
      r.s3_bucket :: text,
      r.s3_key :: text,
      r.sha256 :: bytea,
      r.byte_size :: int8,
      r.captured_at :: timestamptz
    from chat.raw_object r
    where r.uid = $1 :: int8
  |]

-- ----------------------------------------------------------------------------
-- 3. chat.sync_run Statements
-- ----------------------------------------------------------------------------

insertSyncRunStartStmt :: Statement (Int64, UTCTime) Int64
insertSyncRunStartStmt =
  [TH.singletonStatement|
    insert into chat.sync_run
      (account_fk, started_at, outcome)
    values
      ($1 :: int8, $2 :: timestamptz, 'running')
    returning uid :: int8
  |]

finishSyncRunStmt ::
  Statement
    (Int64, UTCTime, Text, Int32, Int32, Int32, Int32, Maybe Text)
    ()
finishSyncRunStmt =
  [TH.resultlessStatement|
    update chat.sync_run
    set
      finished_at = $2 :: timestamptz,
      outcome = $3 :: text,
      threads_discovered = $4 :: int4,
      threads_skipped = $5 :: int4,
      threads_inserted = $6 :: int4,
      threads_updated = $7 :: int4,
      error_detail = $8 :: text?
    where uid = $1 :: int8
  |]

selectSyncRunsByAccountStmt :: Statement Int64 (Vector SyncRunTuple)
selectSyncRunsByAccountStmt =
  [TH.vectorStatement|
    select
      s.uid :: int8,
      s.account_fk :: int8,
      s.started_at :: timestamptz,
      s.finished_at :: timestamptz?,
      s.outcome :: text,
      s.threads_discovered :: int4,
      s.threads_skipped :: int4,
      s.threads_inserted :: int4,
      s.threads_updated :: int4,
      s.error_detail :: text?
    from chat.sync_run s
    where s.account_fk = $1 :: int8
    order by s.uid desc
    limit 100
  |]

-- ----------------------------------------------------------------------------
-- 4. chat.conversation & chat.conversation_previous Statements
-- ----------------------------------------------------------------------------

selectConvUidForUpdateStmt :: Statement (Int64, Text) (Maybe Int64)
selectConvUidForUpdateStmt =
  [TH.maybeStatement|
    select
      c.uid :: int8
    from chat.conversation c
    where c.account_fk = $1 :: int8
      and c.vendor_thread_id = $2 :: text
    for update
  |]

selectConvUidReadStmt :: Statement (Int64, Text) (Maybe Int64)
selectConvUidReadStmt =
  [TH.maybeStatement|
    select
      c.uid :: int8
    from chat.conversation c
    where c.account_fk = $1 :: int8
      and c.vendor_thread_id = $2 :: text
  |]

selectConvCoreByUidStmt :: Statement Int64 (Maybe ConvCoreTuple)
selectConvCoreByUidStmt =
  [TH.maybeStatement|
    select
      c.uid :: int8,
      c.eid :: uuid,
      c.account_fk :: int8,
      c.vendor :: text,
      c.vendor_thread_id :: text,
      c.source_url :: text,
      c.title :: text,
      c.remote_created_at :: timestamptz?,
      c.remote_updated_at :: timestamptz?,
      c.active_leaf_vendor_id :: text?,
      c.content_sha256 :: bytea
    from chat.conversation c
    where c.uid = $1 :: int8
  |]

selectConvMetaByUidStmt :: Statement Int64 (Maybe ConvMetaTuple)
selectConvMetaByUidStmt =
  [TH.maybeStatement|
    select
      c.message_count :: int4,
      c.conversation_meta :: jsonb,
      c.latest_raw_fk :: int8?,
      c.first_ingested_at :: timestamptz,
      c.last_synced_at :: timestamptz
    from chat.conversation c
    where c.uid = $1 :: int8
  |]

insertConversationStmt ::
  Statement
    (Int64, Text, Text, Text, Text, Maybe UTCTime, Maybe UTCTime, Maybe Text, ByteString, Int32, Value, Maybe Int64)
    (Int64, UUID)
insertConversationStmt =
  [TH.singletonStatement|
    insert into chat.conversation
      ( account_fk
      , vendor
      , vendor_thread_id
      , source_url
      , title
      , remote_created_at
      , remote_updated_at
      , active_leaf_vendor_id
      , content_sha256
      , message_count
      , conversation_meta
      , latest_raw_fk
      )
    values
      ( $1 :: int8
      , $2 :: text
      , $3 :: text
      , $4 :: text
      , $5 :: text
      , $6 :: timestamptz?
      , $7 :: timestamptz?
      , $8 :: text?
      , $9 :: bytea
      , $10 :: int4
      , $11 :: jsonb
      , $12 :: int8?
      )
    returning
      uid :: int8,
      eid :: uuid
  |]

touchConversationSyncedStmt ::
  Statement
    (Int64, Text, Maybe UTCTime, Maybe Int64, UTCTime)
    ()
touchConversationSyncedStmt =
  [TH.resultlessStatement|
    update chat.conversation
    set
      source_url = $2 :: text,
      remote_updated_at = coalesce($3 :: timestamptz?, remote_updated_at),
      latest_raw_fk = coalesce($4 :: int8?, latest_raw_fk),
      last_synced_at = $5 :: timestamptz
    where uid = $1 :: int8
  |]

updateConversationRemoteTimesStmt :: Statement (Int64, Maybe UTCTime, Maybe UTCTime) ()
updateConversationRemoteTimesStmt =
  [TH.resultlessStatement|
    update chat.conversation
    set
      remote_created_at = coalesce($2 :: timestamptz?, remote_created_at),
      remote_updated_at = coalesce($3 :: timestamptz?, remote_updated_at)
    where uid = $1 :: int8
  |]

updateConversationHeaderStmt ::
  Statement
    (Int64, Text, Text, Maybe UTCTime, Maybe Text, ByteString, Int32, Value, Maybe Int64, UTCTime)
    ()
updateConversationHeaderStmt =
  [TH.resultlessStatement|
    update chat.conversation
    set
      source_url = $2 :: text,
      title = $3 :: text,
      remote_updated_at = coalesce($4 :: timestamptz?, remote_updated_at),
      active_leaf_vendor_id = $5 :: text?,
      content_sha256 = $6 :: bytea,
      message_count = $7 :: int4,
      conversation_meta = $8 :: jsonb,
      latest_raw_fk = coalesce($9 :: int8?, latest_raw_fk),
      last_synced_at = $10 :: timestamptz
    where uid = $1 :: int8
  |]

insertConversationPreviousStmt ::
  Statement
    (Int64, Text, Maybe UTCTime, Maybe Text, ByteString, Int32, Maybe Int64)
    Int64
insertConversationPreviousStmt =
  [TH.singletonStatement|
    insert into chat.conversation_previous
      ( conversation_fk
      , prior_title
      , prior_remote_updated_at
      , prior_active_leaf_vendor_id
      , prior_content_sha256
      , prior_message_count
      , prior_raw_fk
      )
    values
      ( $1 :: int8
      , $2 :: text
      , $3 :: timestamptz?
      , $4 :: text?
      , $5 :: bytea
      , $6 :: int4
      , $7 :: int8?
      )
    returning uid :: int8
  |]

countConversationPreviousStmt :: Statement Int64 Int64
countConversationPreviousStmt =
  [TH.singletonStatement|
    select
      count(*) :: int8
    from chat.conversation_previous p
    where p.conversation_fk = $1 :: int8
  |]

selectKnownThreadIdsByAccountStmt :: Statement Int64 (Vector Text)
selectKnownThreadIdsByAccountStmt =
  [TH.vectorStatement|
    select
      c.vendor_thread_id :: text
    from chat.conversation c
    where c.account_fk = $1 :: int8
  |]

selectKnownThreadWatermarksByAccountStmt :: Statement Int64 (Vector (Text, Maybe UTCTime))
selectKnownThreadWatermarksByAccountStmt =
  [TH.vectorStatement|
    select
      c.vendor_thread_id :: text,
      c.remote_updated_at :: timestamptz?
    from chat.conversation c
    where c.account_fk = $1 :: int8
  |]

selectConversationOverviewsStmt :: Statement () (Vector ConvOverviewTuple)
selectConversationOverviewsStmt =
  [TH.vectorStatement|
    select
      v.conversation_uid :: int8,
      v.conversation_eid :: uuid,
      v.account_uid :: int8,
      v.account_label :: text,
      v.vendor :: text,
      v.vendor_thread_id :: text,
      v.title :: text,
      v.source_url :: text,
      v.message_count :: int4,
      v.content_sha256_hex :: text,
      v.last_synced_at :: timestamptz
    from chat.v_conversation_overview v
    order by v.last_synced_at desc, v.conversation_uid desc
    limit 200
  |]

selectConversationOverviewsByAccountStmt :: Statement Int64 (Vector ConvOverviewTuple)
selectConversationOverviewsByAccountStmt =
  [TH.vectorStatement|
    select
      v.conversation_uid :: int8,
      v.conversation_eid :: uuid,
      v.account_uid :: int8,
      v.account_label :: text,
      v.vendor :: text,
      v.vendor_thread_id :: text,
      v.title :: text,
      v.source_url :: text,
      v.message_count :: int4,
      v.content_sha256_hex :: text,
      v.last_synced_at :: timestamptz
    from chat.v_conversation_overview v
    where v.account_uid = $1 :: int8
    order by v.last_synced_at desc, v.conversation_uid desc
    limit 200
  |]

-- ----------------------------------------------------------------------------
-- 5. chat.message, chat.message_block, & chat.message_previous Statements
-- ----------------------------------------------------------------------------

selectMessagesCoreByConvStmt :: Statement Int64 (Vector MsgCoreTuple)
selectMessagesCoreByConvStmt =
  [TH.vectorStatement|
    select
      m.uid :: int8,
      m.eid :: uuid,
      m.seq_no :: int4,
      m.vendor_msg_id :: text?,
      m.vendor_parent_id :: text?,
      m.role :: text,
      m.author_name :: text?,
      m.remote_created_at :: timestamptz?,
      m.remote_updated_at :: timestamptz?,
      m.is_complete :: bool,
      m.msg_sha256 :: bytea
    from chat.message m
    where m.conversation_fk = $1 :: int8
    order by m.seq_no
  |]

selectMessagesMetaByConvStmt :: Statement Int64 (Vector MsgMetaTuple)
selectMessagesMetaByConvStmt =
  [TH.vectorStatement|
    select
      m.uid :: int8,
      m.vendor_meta :: jsonb,
      m.raw_object_fk :: int8?,
      m.ingested_at :: timestamptz
    from chat.message m
    where m.conversation_fk = $1 :: int8
    order by m.seq_no
  |]

selectBlocksByConvStmt :: Statement Int64 (Vector BlockTuple)
selectBlocksByConvStmt =
  [TH.vectorStatement|
    select
      b.uid :: int8,
      b.eid :: uuid,
      b.message_fk :: int8,
      b.block_seq :: int4,
      b.block_kind :: text,
      b.language :: text?,
      b.title :: text?,
      b.body_text :: text,
      b.structured_payload :: jsonb,
      b.block_sha256 :: bytea
    from chat.message_block b
      join chat.message m on m.uid = b.message_fk
    where m.conversation_fk = $1 :: int8
    order by m.seq_no, b.block_seq
  |]

insertMessageStmt ::
  Statement
    (Int64, Int32, Maybe Text, Maybe Text, Text, Maybe Text, Maybe UTCTime, Maybe UTCTime, Bool, ByteString, Value, Maybe Int64)
    (Int64, UUID)
insertMessageStmt =
  [TH.singletonStatement|
    insert into chat.message
      ( conversation_fk
      , seq_no
      , vendor_msg_id
      , vendor_parent_id
      , role
      , author_name
      , remote_created_at
      , remote_updated_at
      , is_complete
      , msg_sha256
      , vendor_meta
      , raw_object_fk
      )
    values
      ( $1 :: int8
      , $2 :: int4
      , $3 :: text?
      , $4 :: text?
      , $5 :: text
      , $6 :: text?
      , $7 :: timestamptz?
      , $8 :: timestamptz?
      , $9 :: bool
      , $10 :: bytea
      , $11 :: jsonb
      , $12 :: int8?
      )
    returning
      uid :: int8,
      eid :: uuid
  |]

updateMessageRemoteTimesStmt :: Statement (Int64, Maybe UTCTime, Maybe UTCTime) ()
updateMessageRemoteTimesStmt =
  [TH.resultlessStatement|
    update chat.message
    set
      remote_created_at = coalesce($2 :: timestamptz?, remote_created_at),
      remote_updated_at = coalesce($3 :: timestamptz?, remote_updated_at)
    where uid = $1 :: int8
  |]

insertMessageBlockStmt ::
  Statement
    (Int64, Int32, Text, Maybe Text, Maybe Text, Text, Value, ByteString)
    (Int64, UUID)
insertMessageBlockStmt =
  [TH.singletonStatement|
    insert into chat.message_block
      ( message_fk
      , block_seq
      , block_kind
      , language
      , title
      , body_text
      , structured_payload
      , block_sha256
      )
    values
      ( $1 :: int8
      , $2 :: int4
      , $3 :: text
      , $4 :: text?
      , $5 :: text?
      , $6 :: text
      , $7 :: jsonb
      , $8 :: bytea
      )
    returning
      uid :: int8,
      eid :: uuid
  |]

deleteMessagesFromSeqStmt :: Statement (Int64, Int32) ()
deleteMessagesFromSeqStmt =
  [TH.resultlessStatement|
    delete from chat.message
    where conversation_fk = $1 :: int8
      and seq_no >= $2 :: int4
  |]

insertMessagePreviousCoreStmt ::
  Statement
    (Int64, UUID, Int32, Maybe Text, Maybe Text, Text, Maybe Text, Maybe UTCTime, Maybe UTCTime, Bool, ByteString, Text)
    Int64
insertMessagePreviousCoreStmt =
  [TH.singletonStatement|
    insert into chat.message_previous
      ( conversation_fk
      , prior_message_eid
      , prior_seq_no
      , vendor_msg_id
      , vendor_parent_id
      , role
      , author_name
      , remote_created_at
      , remote_updated_at
      , was_complete
      , msg_sha256
      , archive_reason
      )
    values
      ( $1 :: int8
      , $2 :: uuid
      , $3 :: int4
      , $4 :: text?
      , $5 :: text?
      , $6 :: text
      , $7 :: text?
      , $8 :: timestamptz?
      , $9 :: timestamptz?
      , $10 :: bool
      , $11 :: bytea
      , $12 :: text
      )
    returning uid :: int8
  |]

updateMessagePreviousPayloadStmt :: Statement (Int64, Value, Value, Maybe Int64) ()
updateMessagePreviousPayloadStmt =
  [TH.resultlessStatement|
    update chat.message_previous
    set
      vendor_meta = $2 :: jsonb,
      archived_blocks = $3 :: jsonb,
      raw_object_fk = $4 :: int8?
    where uid = $1 :: int8
  |]

selectMessagePreviousByConvStmt :: Statement Int64 (Vector MsgPrevTuple)
selectMessagePreviousByConvStmt =
  [TH.vectorStatement|
    select
      p.uid :: int8,
      p.prior_message_eid :: uuid,
      p.prior_seq_no :: int4,
      p.vendor_msg_id :: text?,
      p.role :: text,
      p.was_complete :: bool,
      p.msg_sha256 :: bytea,
      p.archived_blocks :: jsonb,
      p.archive_reason :: text,
      p.superseded_at :: timestamptz
    from chat.message_previous p
    where p.conversation_fk = $1 :: int8
    order by p.uid
  |]
