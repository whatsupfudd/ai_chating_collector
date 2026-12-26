{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Core.Model
  ( AccountAuthState (..)
  , accountAuthStateToText
  , parseAccountAuthState
  , allAccountAuthStates
  , RawCaptureKind (..)
  , rawCaptureKindToText
  , parseRawCaptureKind
  , allRawCaptureKinds
  , MessageRole (..)
  , messageRoleToText
  , parseMessageRole
  , allMessageRoles
  , BlockKind (..)
  , blockKindToText
  , parseBlockKind
  , allBlockKinds
  , ArchiveReason (..)
  , archiveReasonToText
  , parseArchiveReason
  , allArchiveReasons
  , SyncRunOutcome (..)
  , syncRunOutcomeToText
  , parseSyncRunOutcome
  , allSyncRunOutcomes
  , ChatAccountSpec (..)
  , ChatAccountRow (..)
  , RawObjectSpec (..)
  , RawObjectRow (..)
  , CanonicalBlock (..)
  , CanonicalMessage (..)
  , CanonicalConversation (..)
  , mkMarkdownBlock
  ) where

import Collector.Core.Types (VendorId (..))
import Data.Aeson (FromJSON, ToJSON, Value, object)
import Data.ByteString (ByteString)
import Data.Int (Int32, Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.UUID (UUID)
import GHC.Generics (Generic)

-- ----------------------------------------------------------------------------
-- Account Auth State ('chat.account.auth_status')
-- ----------------------------------------------------------------------------

data AccountAuthState
  = AcctAuthOk
  | AcctAuthRequired
  | AcctAuthUnknown
  | AcctAuthDisabled
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (FromJSON, ToJSON)

allAccountAuthStates :: [AccountAuthState]
allAccountAuthStates = [minBound .. maxBound]

accountAuthStateToText :: AccountAuthState -> Text
accountAuthStateToText st =
  case st of
    AcctAuthOk -> "ok"
    AcctAuthRequired -> "auth_required"
    AcctAuthUnknown -> "unknown"
    AcctAuthDisabled -> "disabled"

parseAccountAuthState :: Text -> Maybe AccountAuthState
parseAccountAuthState raw =
  case T.toLower (T.strip raw) of
    "ok" -> Just AcctAuthOk
    "auth_required" -> Just AcctAuthRequired
    "unknown" -> Just AcctAuthUnknown
    "disabled" -> Just AcctAuthDisabled
    _ -> Nothing

-- ----------------------------------------------------------------------------
-- S3 Raw Capture Kind ('chat.raw_object.capture_kind')
-- ----------------------------------------------------------------------------

data RawCaptureKind
  = CaptureNdjsonBundle
  | CaptureOaiJson
  | CaptureClaudeJson
  | CaptureGeminiDom
  | CaptureDomSnapshot
  | CaptureDiscoveryList
  | CaptureProbeBundle
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (FromJSON, ToJSON)

allRawCaptureKinds :: [RawCaptureKind]
allRawCaptureKinds = [minBound .. maxBound]

rawCaptureKindToText :: RawCaptureKind -> Text
rawCaptureKindToText k =
  case k of
    CaptureNdjsonBundle -> "ndjson_bundle"
    CaptureOaiJson -> "oai_json"
    CaptureClaudeJson -> "claude_json"
    CaptureGeminiDom -> "gemini_dom"
    CaptureDomSnapshot -> "dom_snapshot"
    CaptureDiscoveryList -> "discovery_list"
    CaptureProbeBundle -> "probe_bundle"

parseRawCaptureKind :: Text -> Maybe RawCaptureKind
parseRawCaptureKind raw =
  case T.toLower (T.strip raw) of
    "ndjson_bundle" -> Just CaptureNdjsonBundle
    "oai_json" -> Just CaptureOaiJson
    "claude_json" -> Just CaptureClaudeJson
    "gemini_dom" -> Just CaptureGeminiDom
    "dom_snapshot" -> Just CaptureDomSnapshot
    "discovery_list" -> Just CaptureDiscoveryList
    "probe_bundle" -> Just CaptureProbeBundle
    _ -> Nothing

-- ----------------------------------------------------------------------------
-- Message Role ('chat.message.role' — arbitrary sequence order permitted)
-- ----------------------------------------------------------------------------

data MessageRole
  = RoleUser
  | RoleAssistant
  | RoleSystem
  | RoleTool
  | RoleUnknown
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (FromJSON, ToJSON)

allMessageRoles :: [MessageRole]
allMessageRoles = [minBound .. maxBound]

messageRoleToText :: MessageRole -> Text
messageRoleToText r =
  case r of
    RoleUser -> "user"
    RoleAssistant -> "assistant"
    RoleSystem -> "system"
    RoleTool -> "tool"
    RoleUnknown -> "unknown"

parseMessageRole :: Text -> Maybe MessageRole
parseMessageRole raw =
  case T.toLower (T.strip raw) of
    "user" -> Just RoleUser
    "human" -> Just RoleUser
    "assistant" -> Just RoleAssistant
    "model" -> Just RoleAssistant
    "system" -> Just RoleSystem
    "developer" -> Just RoleSystem
    "tool" -> Just RoleTool
    "unknown" -> Just RoleUnknown
    _ -> Nothing

-- ----------------------------------------------------------------------------
-- Content Block Kind ('chat.message_block.block_kind')
-- ----------------------------------------------------------------------------

data BlockKind
  = BlockMarkdown
  | BlockThinking
  | BlockCode
  | BlockArtifact
  | BlockToolCall
  | BlockToolResult
  | BlockSources
  | BlockMediaPointer
  | BlockSystemError
  | BlockOpaque
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (FromJSON, ToJSON)

allBlockKinds :: [BlockKind]
allBlockKinds = [minBound .. maxBound]

blockKindToText :: BlockKind -> Text
blockKindToText bk =
  case bk of
    BlockMarkdown -> "markdown"
    BlockThinking -> "thinking"
    BlockCode -> "code"
    BlockArtifact -> "artifact"
    BlockToolCall -> "tool_call"
    BlockToolResult -> "tool_result"
    BlockSources -> "sources"
    BlockMediaPointer -> "media_pointer"
    BlockSystemError -> "system_error"
    BlockOpaque -> "opaque"

parseBlockKind :: Text -> Maybe BlockKind
parseBlockKind raw =
  case T.toLower (T.strip raw) of
    "markdown" -> Just BlockMarkdown
    "thinking" -> Just BlockThinking
    "code" -> Just BlockCode
    "artifact" -> Just BlockArtifact
    "tool_call" -> Just BlockToolCall
    "tool_result" -> Just BlockToolResult
    "sources" -> Just BlockSources
    "media_pointer" -> Just BlockMediaPointer
    "system_error" -> Just BlockSystemError
    "opaque" -> Just BlockOpaque
    _ -> Nothing

-- ----------------------------------------------------------------------------
-- Message Revision Archive Reason ('chat.message_previous.archive_reason')
-- ----------------------------------------------------------------------------

data ArchiveReason
  = ReasonEdited
  | ReasonStreamCompleted
  | ReasonBranchSwitched
  | ReasonTruncated
  | ReasonRepaired
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (FromJSON, ToJSON)

allArchiveReasons :: [ArchiveReason]
allArchiveReasons = [minBound .. maxBound]

archiveReasonToText :: ArchiveReason -> Text
archiveReasonToText ar =
  case ar of
    ReasonEdited -> "edited"
    ReasonStreamCompleted -> "stream_completed"
    ReasonBranchSwitched -> "branch_switched"
    ReasonTruncated -> "truncated"
    ReasonRepaired -> "repaired"

parseArchiveReason :: Text -> Maybe ArchiveReason
parseArchiveReason raw =
  case T.toLower (T.strip raw) of
    "edited" -> Just ReasonEdited
    "stream_completed" -> Just ReasonStreamCompleted
    "branch_switched" -> Just ReasonBranchSwitched
    "truncated" -> Just ReasonTruncated
    "repaired" -> Just ReasonRepaired
    _ -> Nothing

-- ----------------------------------------------------------------------------
-- Sync Run Outcome ('chat.sync_run.outcome')
-- ----------------------------------------------------------------------------

data SyncRunOutcome
  = OutcomeRunning
  | OutcomeOk
  | OutcomeAuthRequired
  | OutcomeCdpError
  | OutcomeStorageError
  | OutcomeDriverError
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (FromJSON, ToJSON)

allSyncRunOutcomes :: [SyncRunOutcome]
allSyncRunOutcomes = [minBound .. maxBound]

syncRunOutcomeToText :: SyncRunOutcome -> Text
syncRunOutcomeToText o =
  case o of
    OutcomeRunning -> "running"
    OutcomeOk -> "ok"
    OutcomeAuthRequired -> "auth_required"
    OutcomeCdpError -> "cdp_error"
    OutcomeStorageError -> "storage_error"
    OutcomeDriverError -> "driver_error"

parseSyncRunOutcome :: Text -> Maybe SyncRunOutcome
parseSyncRunOutcome raw =
  case T.toLower (T.strip raw) of
    "running" -> Just OutcomeRunning
    "ok" -> Just OutcomeOk
    "auth_required" -> Just OutcomeAuthRequired
    "cdp_error" -> Just OutcomeCdpError
    "storage_error" -> Just OutcomeStorageError
    "driver_error" -> Just OutcomeDriverError
    _ -> Nothing

-- ----------------------------------------------------------------------------
-- Account & Raw Object Records
-- ----------------------------------------------------------------------------

data ChatAccountSpec = ChatAccountSpec
  { casVendor :: VendorId
  , casLabel :: Text
  , casProfileLocator :: Text
  , casEntryUrl :: Text
  , casWirePattern :: Maybe Text
  , casDomSelector :: Text
  , casPollIntervalSec :: Int32
  , casTopKRecent :: Int32
  , casEnabled :: Bool
  , casAccountMeta :: Value
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data ChatAccountRow = ChatAccountRow
  { carUid :: Int64
  , carEid :: UUID
  , carVendor :: VendorId
  , carLabel :: Text
  , carProfileLocator :: Text
  , carEntryUrl :: Text
  , carWirePattern :: Maybe Text
  , carDomSelector :: Text
  , carPollIntervalSec :: Int32
  , carTopKRecent :: Int32
  , carEnabled :: Bool
  , carAuthStatus :: AccountAuthState
  , carAccountMeta :: Value
  , carLastPolledAt :: Maybe UTCTime
  , carLastSucceededAt :: Maybe UTCTime
  , carLastError :: Maybe Text
  , carCreatedAt :: UTCTime
  , carUpdatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data RawObjectSpec = RawObjectSpec
  { rosAccountUid :: Int64
  , rosVendorThreadId :: Maybe Text
  , rosCaptureKind :: RawCaptureKind
  , rosContentType :: Text
  , rosS3Bucket :: Text
  , rosS3Key :: Text
  , rosSha256 :: ByteString
  , rosByteSize :: Int64
  }
  deriving stock (Eq, Show)

data RawObjectRow = RawObjectRow
  { rorUid :: Int64
  , rorEid :: UUID
  , rorAccountUid :: Int64
  , rorVendorThreadId :: Maybe Text
  , rorCaptureKind :: RawCaptureKind
  , rorContentType :: Text
  , rorS3Bucket :: Text
  , rorS3Key :: Text
  , rorSha256 :: ByteString
  , rorByteSize :: Int64
  , rorCapturedAt :: UTCTime
  }
  deriving stock (Eq, Show)

-- ----------------------------------------------------------------------------
-- Unified Vendor-Neutral Conversation & Non-Alternating Message Sequence
-- ----------------------------------------------------------------------------

data CanonicalBlock = CanonicalBlock
  { cbKind :: BlockKind
  , cbLanguage :: Maybe Text
  , cbTitle :: Maybe Text
  , cbBodyText :: Text
  , cbStructuredPayload :: Value
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

mkMarkdownBlock :: Text -> CanonicalBlock
mkMarkdownBlock md =
  CanonicalBlock
    { cbKind = BlockMarkdown
    , cbLanguage = Nothing
    , cbTitle = Nothing
    , cbBodyText = md
    , cbStructuredPayload = object []
    }

data CanonicalMessage = CanonicalMessage
  { cmVendorMsgId :: Maybe Text
  , cmVendorParentId :: Maybe Text
  , cmRole :: MessageRole
  , cmAuthorName :: Maybe Text
  , cmRemoteCreatedAt :: Maybe UTCTime
  , cmRemoteUpdatedAt :: Maybe UTCTime
  , cmIsComplete :: Bool
  , cmBlocks :: [CanonicalBlock]
  , cmVendorMeta :: Value
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data CanonicalConversation = CanonicalConversation
  { ccVendor :: VendorId
  , ccVendorThreadId :: Text
  , ccSourceUrl :: Text
  , ccTitle :: Text
  , ccRemoteCreatedAt :: Maybe UTCTime
  , ccRemoteUpdatedAt :: Maybe UTCTime
  , ccActiveLeafVendorId :: Maybe Text
  , ccMessages :: [CanonicalMessage]
  , ccConversationMeta :: Value
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)
