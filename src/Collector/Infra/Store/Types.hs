{-# LANGUAGE DerivingStrategies #-}

module Collector.Infra.Store.Types
  ( StoreError (..)
  , renderStoreError
  , PersistedBlock (..)
  , PersistedMessage (..)
  , PersistedConversation (..)
  , UpsertOutcome (..)
  , UpsertReport (..)
  , ConversationOverviewRow (..)
  , MessageRevisionRow (..)
  , SyncRunCounts (..)
  , zeroSyncRunCounts
  , SyncRunRow (..)
  ) where

import Collector.Core.Hash (Digest256)
import Collector.Core.Model
  ( ArchiveReason
  , CanonicalBlock
  , CanonicalConversation
  , CanonicalMessage
  , MessageRole
  , SyncRunOutcome
  )
import Collector.Core.Types (VendorId)
import Data.Aeson (Value)
import Data.Int (Int32, Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)

data StoreError
  = StoreUsageError Text
  | StoreDecodeError Text
  | StoreValidationError Text
  | StoreNotFound Text
  | StoreConflict Text
  deriving stock (Eq, Show)

renderStoreError :: StoreError -> Text
renderStoreError err =
  case err of
    StoreUsageError msg -> "PostgreSQL usage error: " <> msg
    StoreDecodeError msg -> "Database row decode error: " <> msg
    StoreValidationError msg -> "Store validation error: " <> msg
    StoreNotFound msg -> "Record not found: " <> msg
    StoreConflict msg -> "Database conflict: " <> msg

data PersistedBlock = PersistedBlock
  { pbUid :: Int64
  , pbEid :: UUID
  , pbBlockSeq :: Int32
  , pbBlock :: CanonicalBlock
  , pbSha256 :: Digest256
  }
  deriving stock (Eq, Show)

data PersistedMessage = PersistedMessage
  { pmUid :: Int64
  , pmEid :: UUID
  , pmSeqNo :: Int32
  , pmMessage :: CanonicalMessage
  , pmBlocks :: [PersistedBlock]
  , pmSha256 :: Digest256
  , pmRawObjectFk :: Maybe Int64
  , pmIngestedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data PersistedConversation = PersistedConversation
  { pcUid :: Int64
  , pcEid :: UUID
  , pcAccountUid :: Int64
  , pcConversation :: CanonicalConversation
  , pcMessages :: [PersistedMessage]
  , pcMessageCount :: Int32
  , pcContentSha256 :: Digest256
  , pcLatestRawFk :: Maybe Int64
  , pcFirstIngestedAt :: UTCTime
  , pcLastSyncedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data UpsertOutcome
  = ConvInserted
  | ConvUnchanged
  | ConvUpdated
  deriving stock (Eq, Show)

data UpsertReport = UpsertReport
  { urConversationUid :: Int64
  , urConversationEid :: UUID
  , urOutcome :: UpsertOutcome
  , urKeptPrefixCount :: Int32
  , urInsertedMessages :: Int32
  , urArchivedMessages :: Int32
  , urTotalMessages :: Int32
  , urContentSha256 :: Digest256
  }
  deriving stock (Eq, Show)

data ConversationOverviewRow = ConversationOverviewRow
  { corConversationUid :: Int64
  , corConversationEid :: UUID
  , corAccountUid :: Int64
  , corAccountLabel :: Text
  , corVendor :: VendorId
  , corVendorThreadId :: Text
  , corTitle :: Text
  , corSourceUrl :: Text
  , corMessageCount :: Int32
  , corContentSha256Hex :: Text
  , corLastSyncedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data MessageRevisionRow = MessageRevisionRow
  { mrrUid :: Int64
  , mrrPriorMessageEid :: UUID
  , mrrPriorSeqNo :: Int32
  , mrrVendorMsgId :: Maybe Text
  , mrrRole :: MessageRole
  , mrrWasComplete :: Bool
  , mrrMsgSha256 :: Digest256
  , mrrArchivedBlocks :: Value
  , mrrArchiveReason :: ArchiveReason
  , mrrSupersededAt :: UTCTime
  }
  deriving stock (Eq, Show)

data SyncRunCounts = SyncRunCounts
  { srcDiscovered :: Int32
  , srcSkipped :: Int32
  , srcInserted :: Int32
  , srcUpdated :: Int32
  }
  deriving stock (Eq, Show)

zeroSyncRunCounts :: SyncRunCounts
zeroSyncRunCounts =
  SyncRunCounts
    { srcDiscovered = 0
    , srcSkipped = 0
    , srcInserted = 0
    , srcUpdated = 0
    }

data SyncRunRow = SyncRunRow
  { srrUid :: Int64
  , srrAccountUid :: Int64
  , srrStartedAt :: UTCTime
  , srrFinishedAt :: Maybe UTCTime
  , srrOutcome :: SyncRunOutcome
  , srrCounts :: SyncRunCounts
  , srrErrorDetail :: Maybe Text
  }
  deriving stock (Eq, Show)
