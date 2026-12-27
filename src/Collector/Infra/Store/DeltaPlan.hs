{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Infra.Store.DeltaPlan
  ( ArchivedMessagePlan (..)
  , UpdateSequencePlan (..)
  , ConversationDeltaPlan (..)
  , isAccountDue
  , accountToTarget
  , computeCommonPrefixLen
  , inferArchiveReason
  , serializeArchivedBlocks
  , planConversationDelta
  ) where

import Collector.Core.Hash
  ( NormalizedConversation (..)
  , NormalizedMessage (..)
  , digestHex
  )
import Collector.Core.Model
  ( AccountAuthState (..)
  , ArchiveReason (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , ChatAccountRow (..)
  , blockKindToText
  )
import Collector.Core.Types (AccountTarget (..))
import Collector.Infra.Browser.Endpoint (parseEndpointLocator)
import Collector.Infra.Store.Types
  ( PersistedBlock (..)
  , PersistedConversation (..)
  , PersistedMessage (..)
  )
import Data.Aeson (Value, object, toJSON, (.=))
import Data.Int (Int32)
import Data.Text (Text)
import Data.Time (UTCTime, diffUTCTime)
import qualified Data.UUID as UUID

data ArchivedMessagePlan = ArchivedMessagePlan
  { ampSource :: PersistedMessage
  , ampArchivedBlocks :: Value
  , ampReason :: ArchiveReason
  }
  deriving stock (Eq, Show)

data UpdateSequencePlan = UpdateSequencePlan
  { uspExisting :: PersistedConversation
  , uspIncoming :: NormalizedConversation
  , uspKeptPrefixLen :: Int32
  , uspArchiveTail :: [ArchivedMessagePlan]
  , uspInsertTail :: [NormalizedMessage]
  }
  deriving stock (Eq, Show)

data ConversationDeltaPlan
  = DeltaInsertNew NormalizedConversation
  | DeltaTouchUnchanged PersistedConversation NormalizedConversation
  | DeltaUpdateSequence UpdateSequencePlan
  deriving stock (Eq, Show)

-- | Pure eligibility check for periodic daemon polling. Accounts that are
-- disabled or paused on an authentication challenge are skipped until operator
-- intervention.
isAccountDue :: UTCTime -> ChatAccountRow -> Bool
isAccountDue now acct =
  acct.carEnabled
    && acct.carAuthStatus /= AcctAuthRequired
    && acct.carAuthStatus /= AcctAuthDisabled
    && case acct.carLastPolledAt of
      Nothing -> True
      Just lastPolled ->
        diffUTCTime now lastPolled >= fromIntegral (max 1 acct.carPollIntervalSec)

-- | Convert a persisted 'ChatAccountRow' into a browser 'AccountTarget',
-- extracting optional Host_B @(host, port)@ overrides from @profile_locator@.
accountToTarget :: ChatAccountRow -> AccountTarget
accountToTarget acct =
  let (mbHost, mbPort) =
        case parseEndpointLocator acct.carProfileLocator of
          Just (h, p) -> (h, Just p)
          Nothing -> (Nothing, Nothing)
   in AccountTarget
        { targetId = UUID.toText acct.carEid
        , targetLabel = acct.carLabel
        , targetVendor = acct.carVendor
        , targetUrl = acct.carEntryUrl
        , targetCdpHost = mbHost
        , targetCdpPort = mbPort
        , targetWirePattern = acct.carWirePattern
        , targetDomSelector = acct.carDomSelector
        }

-- | Count the longest leading sequence of messages (0 .. p-1) whose sequence
-- index, role, canonical SHA-256 digest, and optional vendor message ID match.
computeCommonPrefixLen :: [PersistedMessage] -> [NormalizedMessage] -> Int
computeCommonPrefixLen = go 0
  where
    go !acc (pm : pRest) (nm : nRest)
      | messageMatches pm nm = go (acc + 1) pRest nRest
      | otherwise = acc
    go !acc _ _ = acc

    messageMatches :: PersistedMessage -> NormalizedMessage -> Bool
    messageMatches pm nm =
      pm.pmSeqNo == nm.nmSeqNo
        && pm.pmSha256 == nm.nmSha256
        && pm.pmMessage.cmRole == nm.nmMessage.cmRole
        && compatibleVendorMsgIds pm.pmMessage.cmVendorMsgId nm.nmMessage.cmVendorMsgId

compatibleVendorMsgIds :: Maybe Text -> Maybe Text -> Bool
compatibleVendorMsgIds (Just a) (Just b) = a == b
compatibleVendorMsgIds _ _ = True

-- | Classify why an existing message tail was superseded at the divergence index.
inferArchiveReason :: [PersistedMessage] -> [NormalizedMessage] -> ArchiveReason
inferArchiveReason oldTail newTail =
  case (oldTail, newTail) of
    ([], _) -> ReasonEdited
    (_ : _, []) -> ReasonTruncated
    (oldFirst : _, newFirst : _)
      | not oldFirst.pmMessage.cmIsComplete
          && newFirst.nmMessage.cmIsComplete
          && oldFirst.pmMessage.cmRole == newFirst.nmMessage.cmRole
          && compatibleVendorMsgIds oldFirst.pmMessage.cmVendorMsgId newFirst.nmMessage.cmVendorMsgId ->
          ReasonStreamCompleted
      | divergedVendorIds oldFirst.pmMessage.cmVendorMsgId newFirst.nmMessage.cmVendorMsgId ->
          ReasonBranchSwitched
      | otherwise ->
          ReasonEdited
  where
    divergedVendorIds (Just a) (Just b) = a /= b
    divergedVendorIds _ _ = False

serializeArchivedBlocks :: [PersistedBlock] -> Value
serializeArchivedBlocks blocks =
  toJSON
    [ object
        [ "block_seq" .= pb.pbBlockSeq
        , "block_kind" .= blockKindToText pb.pbBlock.cbKind
        , "language" .= pb.pbBlock.cbLanguage
        , "title" .= pb.pbBlock.cbTitle
        , "body_text" .= pb.pbBlock.cbBodyText
        , "structured_payload" .= pb.pbBlock.cbStructuredPayload
        , "block_sha256" .= digestHex pb.pbSha256
        ]
    | pb <- blocks
    ]

-- | Plan an incremental conversation upsert without assuming alternating roles.
planConversationDelta :: Maybe PersistedConversation -> NormalizedConversation -> ConversationDeltaPlan
planConversationDelta Nothing incoming = DeltaInsertNew incoming
planConversationDelta (Just existing) incoming =
  let prefixCount = computeCommonPrefixLen existing.pcMessages incoming.ncMessages
      oldLen = length existing.pcMessages
      newLen = length incoming.ncMessages
      sameDigest = existing.pcContentSha256 == incoming.ncContentSha256
      sameTitle = existing.pcConversation.ccTitle == incoming.ncConversation.ccTitle
      sameLeaf = existing.pcConversation.ccActiveLeafVendorId == incoming.ncConversation.ccActiveLeafVendorId
   in if sameDigest && sameTitle && sameLeaf && prefixCount == oldLen && oldLen == newLen
        then DeltaTouchUnchanged existing incoming
        else
          let oldTail = drop prefixCount existing.pcMessages
              newTail = drop prefixCount incoming.ncMessages
              reason = inferArchiveReason oldTail newTail
              archiveTail =
                [ ArchivedMessagePlan
                    { ampSource = pm
                    , ampArchivedBlocks = serializeArchivedBlocks pm.pmBlocks
                    , ampReason = reason
                    }
                | pm <- oldTail
                ]
           in DeltaUpdateSequence
                UpdateSequencePlan
                  { uspExisting = existing
                  , uspIncoming = incoming
                  , uspKeptPrefixLen = fromIntegral prefixCount
                  , uspArchiveTail = archiveTail
                  , uspInsertTail = newTail
                  }
