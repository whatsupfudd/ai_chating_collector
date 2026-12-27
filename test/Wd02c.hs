module Wd02c
  ( tests
  ) where

import Collector.Core.Hash
  ( NormalizedBlock (..)
  , NormalizedConversation (..)
  , NormalizedMessage (..)
  , normalizeConversation
  )
import Collector.Core.Model
  ( AccountAuthState (..)
  , ArchiveReason (..)
  , BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , ChatAccountRow (..)
  , ChatAccountSpec (..)
  , MessageRole (..)
  , RawCaptureKind (..)
  , RawObjectSpec (..)
  , mkMarkdownBlock
  )
import Collector.Core.Types (AccountTarget (..), VendorId (..))
import Collector.Infra.Store.AccountRepo (validateAccountSpec)
import Collector.Infra.Store.DeltaPlan
  ( ArchivedMessagePlan (..)
  , ConversationDeltaPlan (..)
  , UpdateSequencePlan (..)
  , accountToTarget
  , isAccountDue
  , planConversationDelta
  )
import Collector.Infra.Store.RawRepo (validateRawObjectSpec)
import Collector.Infra.Store.Types
  ( PersistedBlock (..)
  , PersistedConversation (..)
  , PersistedMessage (..)
  )
import Data.Aeson (object, (.=))
import qualified Data.ByteString as BS
import Data.Text (Text)
import Data.Time (UTCTime, addUTCTime)
import qualified Data.UUID as UUID
import Test.Hspec

tsBase :: UTCTime
tsBase = read "2026-12-26 15:00:00 UTC"

dummyUuid :: UUID.UUID
dummyUuid = UUID.nil

toPersisted :: NormalizedConversation -> PersistedConversation
toPersisted nc =
  PersistedConversation
    { pcUid = 42
    , pcEid = dummyUuid
    , pcAccountUid = 7
    , pcConversation = nc.ncConversation
    , pcMessages = map toPersistedMsg nc.ncMessages
    , pcMessageCount = nc.ncMessageCount
    , pcContentSha256 = nc.ncContentSha256
    , pcLatestRawFk = Just 99
    , pcFirstIngestedAt = tsBase
    , pcLastSyncedAt = tsBase
    }
  where
    toPersistedMsg :: NormalizedMessage -> PersistedMessage
    toPersistedMsg nm =
      PersistedMessage
        { pmUid = 1000 + fromIntegral nm.nmSeqNo
        , pmEid = dummyUuid
        , pmSeqNo = nm.nmSeqNo
        , pmMessage = nm.nmMessage
        , pmBlocks =
            [ PersistedBlock
                { pbUid = 5000 + fromIntegral nb.nbBlockSeq
                , pbEid = dummyUuid
                , pbBlockSeq = nb.nbBlockSeq
                , pbBlock = nb.nbBlock
                , pbSha256 = nb.nbSha256
                }
            | nb <- nm.nmBlocks
            ]
        , pmSha256 = nm.nmSha256
        , pmRawObjectFk = Just 99
        , pmIngestedAt = tsBase
        }

mkSampleAccount :: Text -> AccountAuthState -> Bool -> Maybe UTCTime -> ChatAccountRow
mkSampleAccount locator authSt en mbLastPolled =
  ChatAccountRow
    { carUid = 1
    , carEid = dummyUuid
    , carVendor = OpenAiChatGpt
    , carLabel = "work-openai"
    , carProfileLocator = locator
    , carEntryUrl = "https://chatgpt.com"
    , carWirePattern = Just "/backend-api/"
    , carDomSelector = "main"
    , carPollIntervalSec = 300
    , carTopKRecent = 12
    , carEnabled = en
    , carAuthStatus = authSt
    , carAccountMeta = object []
    , carLastPolledAt = mbLastPolled
    , carLastSucceededAt = mbLastPolled
    , carLastError = Nothing
    , carCreatedAt = tsBase
    , carUpdatedAt = tsBase
    }

mkMsg :: MessageRole -> Text -> Bool -> Text -> CanonicalMessage
mkMsg role vid complete txt =
  CanonicalMessage
    { cmVendorMsgId = Just vid
    , cmVendorParentId = Nothing
    , cmRole = role
    , cmAuthorName = Nothing
    , cmRemoteCreatedAt = Just tsBase
    , cmRemoteUpdatedAt = Just tsBase
    , cmIsComplete = complete
    , cmBlocks = [mkMarkdownBlock txt]
    , cmVendorMeta = object ["id" .= vid]
    }

tests :: Spec
tests = describe "COL-WD02-C: SQL Support Logic, Sequence Delta Planner & Account Scheduling" $ do
  describe "Account scheduling & Host_B locator projection" $ do
    it "schedules enabled accounts when never polled or interval elapsed, and blocks auth_required/disabled accounts" $ do
      let neverPolled = mkSampleAccount "9222" AcctAuthUnknown True Nothing
      isAccountDue tsBase neverPolled `shouldBe` True

      let recentlyPolled = mkSampleAccount "9222" AcctAuthOk True (Just tsBase)
      isAccountDue (addUTCTime 120 tsBase) recentlyPolled `shouldBe` False
      isAccountDue (addUTCTime 300 tsBase) recentlyPolled `shouldBe` True

      let pausedAuth = mkSampleAccount "9222" AcctAuthRequired True Nothing
      isAccountDue (addUTCTime 900 tsBase) pausedAuth `shouldBe` False

      let disabledAcct = mkSampleAccount "9222" AcctAuthOk False Nothing
      isAccountDue (addUTCTime 900 tsBase) disabledAcct `shouldBe` False

    it "projects Host_B host:port and local port locators into AccountTarget" $ do
      let remoteAcct = mkSampleAccount "192.168.10.55:9224" AcctAuthOk True Nothing
          tgtRemote = accountToTarget remoteAcct
      tgtRemote.targetCdpHost `shouldBe` Just "192.168.10.55"
      tgtRemote.targetCdpPort `shouldBe` Just 9224
      tgtRemote.targetVendor `shouldBe` OpenAiChatGpt

      let localPortAcct = mkSampleAccount "9333" AcctAuthOk True Nothing
          tgtLocal = accountToTarget localPortAcct
      tgtLocal.targetCdpHost `shouldBe` Nothing
      tgtLocal.targetCdpPort `shouldBe` Just 9333

      let namedProfileAcct = mkSampleAccount "profile-claude-work" AcctAuthOk True Nothing
          tgtNamed = accountToTarget namedProfileAcct
      tgtNamed.targetCdpHost `shouldBe` Nothing
      tgtNamed.targetCdpPort `shouldBe` Nothing

  describe "Input specification validators" $ do
    it "rejects invalid account and raw_object specifications before hitting PostgreSQL" $ do
      let badAcct =
            ChatAccountSpec
              { casVendor = GoogleAiMode
              , casLabel = "   "
              , casProfileLocator = "9222"
              , casEntryUrl = "https://www.google.com/ai"
              , casWirePattern = Nothing
              , casDomSelector = ""
              , casPollIntervalSec = 300
              , casTopKRecent = 10
              , casEnabled = True
              , casAccountMeta = object []
              }
      validateAccountSpec badAcct `shouldSatisfy` isLeftE

      let badShaSpec =
            RawObjectSpec
              { rosAccountUid = 1
              , rosVendorThreadId = Just "t1"
              , rosCaptureKind = CaptureOaiJson
              , rosContentType = "application/json"
              , rosS3Bucket = "bkt"
              , rosS3Key = "k1"
              , rosSha256 = BS.replicate 16 0
              , rosByteSize = 10
              }
      validateRawObjectSpec badShaSpec `shouldSatisfy` isLeftE

      let goodShaSpec = badShaSpec {rosSha256 = BS.replicate 32 7}
      validateRawObjectSpec goodShaSpec `shouldSatisfy` isRightE

  describe "Non-alternating ordered message sequence delta planning" $ do
    let baseMsgs =
          [ mkMsg RoleSystem "s0" True "System context"
          , mkMsg RoleUser "u1" True "User prompt 1"
          , mkMsg RoleUser "u2" True "User prompt 2 (consecutive)"
          , CanonicalMessage
              { cmVendorMsgId = Just "a3"
              , cmVendorParentId = Just "u2"
              , cmRole = RoleAssistant
              , cmAuthorName = Nothing
              , cmRemoteCreatedAt = Just tsBase
              , cmRemoteUpdatedAt = Just tsBase
              , cmIsComplete = True
              , cmBlocks =
                  [ CanonicalBlock BlockToolCall Nothing (Just "sql") "SELECT 1" (object [])
                  , mkMarkdownBlock "Running tool..."
                  ]
              , cmVendorMeta = object []
              }
          , mkMsg RoleTool "t4" True "Tool output 1"
          , mkMsg RoleAssistant "a5" False "Streaming partial reply..."
          ]
        baseConv =
          CanonicalConversation
            { ccVendor = AnthropicClaude
            , ccVendorThreadId = "conv-delta-1"
            , ccSourceUrl = "https://claude.ai/chat/conv-delta-1"
            , ccTitle = "Delta Test"
            , ccRemoteCreatedAt = Just tsBase
            , ccRemoteUpdatedAt = Just tsBase
            , ccActiveLeafVendorId = Just "a5"
            , ccMessages = baseMsgs
            , ccConversationMeta = object []
            }
        normBase = normalizeConversation baseConv
        persistedBase = toPersisted normBase

    it "plans DeltaInsertNew when no prior conversation exists" $ do
      planConversationDelta Nothing normBase `shouldBe` DeltaInsertNew normBase

    it "plans DeltaTouchUnchanged when content and header digests are identical" $ do
      let repolled =
            normalizeConversation
              (baseConv {ccRemoteUpdatedAt = Just (addUTCTime 60 tsBase)})
      case planConversationDelta (Just persistedBase) repolled of
        DeltaTouchUnchanged _ _ -> pure ()
        other -> expectationFailure ("Expected DeltaTouchUnchanged, got: " <> show other)

    it "plans pure append without archiving or deleting existing prefix messages" $ do
      let completeBase =
            take 5 baseMsgs <> [mkMsg RoleAssistant "a5" True "Completed reply 5"]
          normComplete = normalizeConversation (baseConv {ccMessages = completeBase})
          persistedComplete = toPersisted normComplete
          appendedConv =
            baseConv
              { ccMessages =
                  completeBase
                    <> [ mkMsg RoleUser "u6" True "Follow-up question"
                       , mkMsg RoleUser "u7" True "Addendum before assistant replies"
                       ]
              , ccActiveLeafVendorId = Just "u7"
              }
      case planConversationDelta (Just persistedComplete) (normalizeConversation appendedConv) of
        DeltaUpdateSequence usp -> do
          usp.uspKeptPrefixLen `shouldBe` 6
          length usp.uspArchiveTail `shouldBe` 0
          map (.nmSeqNo) usp.uspInsertTail `shouldBe` [6, 7]
        other -> expectationFailure ("Expected DeltaUpdateSequence append, got: " <> show other)

    it "classifies incomplete -> complete tail replacement as ReasonStreamCompleted" $ do
      let completedTailConv =
            baseConv
              { ccMessages =
                  take 5 baseMsgs
                    <> [ mkMsg RoleAssistant "a5" True "Streaming partial reply... now finished!"
                       , mkMsg RoleUser "u6" True "Next turn"
                       ]
              , ccActiveLeafVendorId = Just "u6"
              }
      case planConversationDelta (Just persistedBase) (normalizeConversation completedTailConv) of
        DeltaUpdateSequence usp -> do
          usp.uspKeptPrefixLen `shouldBe` 5
          map (.ampReason) usp.uspArchiveTail `shouldBe` [ReasonStreamCompleted]
          map (.nmSeqNo) usp.uspInsertTail `shouldBe` [5, 6]
        other -> expectationFailure ("Expected stream_completed delta, got: " <> show other)

    it "classifies mid-conversation vendor_msg_id divergence as ReasonBranchSwitched" $ do
      let branchedConv =
            baseConv
              { ccMessages =
                  take 2 baseMsgs
                    <> [ mkMsg RoleUser "u2-alt-branch" True "Edited user prompt on sibling branch"
                       , mkMsg RoleAssistant "a3-alt-branch" True "Assistant answer on sibling branch"
                       ]
              , ccActiveLeafVendorId = Just "a3-alt-branch"
              }
      case planConversationDelta (Just persistedBase) (normalizeConversation branchedConv) of
        DeltaUpdateSequence usp -> do
          usp.uspKeptPrefixLen `shouldBe` 2
          length usp.uspArchiveTail `shouldBe` 4
          all (\a -> a.ampReason == ReasonBranchSwitched) usp.uspArchiveTail `shouldBe` True
          map (.nmSeqNo) usp.uspInsertTail `shouldBe` [2, 3]
        other -> expectationFailure ("Expected branch_switched delta, got: " <> show other)
  where
    isLeftE (Left _) = True
    isLeftE (Right _) = False
    isRightE (Right _) = True
    isRightE (Left _) = False
