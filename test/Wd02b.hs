module Wd02b
  ( tests
  ) where

import Collector.Core.Hash
  ( Digest256 (..)
  , NormalizedBlock (..)
  , NormalizedConversation (..)
  , NormalizedMessage (..)
  , digestHex
  , encodeCanonicalJson
  , hashCanonicalValue
  , normalizeConversation
  , parseDigestHex
  )
import Collector.Core.Model
  ( AccountAuthState (..)
  , ArchiveReason (..)
  , BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , MessageRole (..)
  , RawCaptureKind (..)
  , SyncRunOutcome (..)
  , accountAuthStateToText
  , allAccountAuthStates
  , allArchiveReasons
  , allBlockKinds
  , allMessageRoles
  , allRawCaptureKinds
  , allSyncRunOutcomes
  , archiveReasonToText
  , blockKindToText
  , messageRoleToText
  , mkMarkdownBlock
  , parseAccountAuthState
  , parseArchiveReason
  , parseBlockKind
  , parseMessageRole
  , parseRawCaptureKind
  , parseSyncRunOutcome
  , rawCaptureKindToText
  , syncRunOutcomeToText
  )
import Collector.Core.Types (VendorId (..))
import Collector.Infra.Store.SchemaSpec
  ( CatalogSnapshot (..)
  , ColumnSpec (..)
  , InstalledRevision (..)
  , TableSpec (..)
  , defaultCoreSqlPath
  , expectedConstraints
  , expectedIndexes
  , expectedRevisionCode
  , expectedSchemaVersion
  , expectedTables
  , expectedViews
  , verifyCatalogSnapshot
  , verifyDdlScript
  )
import Data.Aeson (object, (.=))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (UTCTime)
import Test.Hspec

syntheticCompleteCatalog :: CatalogSnapshot
syntheticCompleteCatalog =
  let ts0 = read "2026-12-26 12:00:00 UTC" :: UTCTime
      tblSet = Set.fromList [t.tsName | t <- expectedTables]
      vwSet = Set.fromList expectedViews
      colMap =
        Map.fromList
          [ ((t.tsName, c.csName), c.csNotNull)
          | t <- expectedTables
          , c <- t.tsColumns
          ]
      conMap =
        Map.fromList
          [ (cName, (tbl, kind))
          | (cName, tbl, kind) <- expectedConstraints
          ]
      idxMap =
        Map.fromList
          [ (iName, (tbl, isUq))
          | (iName, tbl, isUq) <- expectedIndexes
          ]
   in CatalogSnapshot
        { snapSchemaExists = True
        , snapTables = tblSet
        , snapViews = vwSet
        , snapColumns = colMap
        , snapConstraints = conMap
        , snapIndexes = idxMap
        , snapRevisions =
            [ InstalledRevision
                { irCode = expectedRevisionCode
                , irVersion = expectedSchemaVersion
                , irAppliedAt = ts0
                , irDescription = "Synthetic test revision"
                }
            ]
        }

tests :: Spec
tests = describe "COL-WD02-B: Unified Chat SQL Schema, Domain Codecs & Content Hashing" $ do
  describe "Support/001_chat_core.sql static contract verification" $ do
    it "satisfies every table, view, column, nullability, constraint, index, and domain literal in SchemaSpec" $ do
      sqlText <- TIO.readFile defaultCoreSqlPath
      verifyDdlScript sqlText `shouldBe` []

    it "detects missing tables, columns, constraints, indexes, and version drift in CatalogSnapshot" $ do
      verifyCatalogSnapshot syntheticCompleteCatalog `shouldBe` []

      let missingSchema = syntheticCompleteCatalog {snapSchemaExists = False}
      verifyCatalogSnapshot missingSchema `shouldBe` ["Missing PostgreSQL schema: chat"]

      let droppedMsgSeq =
            syntheticCompleteCatalog
              { snapColumns = Map.delete ("message", "seq_no") syntheticCompleteCatalog.snapColumns
              , snapConstraints = Map.delete "message_conversation_seq_uq" syntheticCompleteCatalog.snapConstraints
              , snapIndexes = Map.delete "raw_object_sha256_idx" syntheticCompleteCatalog.snapIndexes
              }
          errs = verifyCatalogSnapshot droppedMsgSeq
      errs `shouldContain` ["Missing column: chat.message.seq_no"]
      errs `shouldContain` ["Missing constraint on chat.message: message_conversation_seq_uq"]
      errs `shouldContain` ["Missing index on chat.raw_object: raw_object_sha256_idx"]

  describe "Unified domain model enum codecs" $ do
    it "round-trips every SQL CHECK domain enum cleanly" $ do
      [parseAccountAuthState (accountAuthStateToText x) | x <- allAccountAuthStates]
        `shouldBe` map Just allAccountAuthStates
      [parseRawCaptureKind (rawCaptureKindToText x) | x <- allRawCaptureKinds]
        `shouldBe` map Just allRawCaptureKinds
      [parseMessageRole (messageRoleToText x) | x <- allMessageRoles]
        `shouldBe` map Just allMessageRoles
      [parseBlockKind (blockKindToText x) | x <- allBlockKinds]
        `shouldBe` map Just allBlockKinds
      [parseArchiveReason (archiveReasonToText x) | x <- allArchiveReasons]
        `shouldBe` map Just allArchiveReasons
      [parseSyncRunOutcome (syncRunOutcomeToText x) | x <- allSyncRunOutcomes]
        `shouldBe` map Just allSyncRunOutcomes

      -- Vendor alias normalization ("human" -> RoleUser, "model" -> RoleAssistant)
      parseMessageRole "human" `shouldBe` Just RoleUser
      parseMessageRole "model" `shouldBe` Just RoleAssistant
      parseMessageRole "developer" `shouldBe` Just RoleSystem

  describe "Canonical JSON SHA-256 & non-alternating message sequence normalization" $ do
    it "produces identical 32-byte SHA-256 digests regardless of JSON object key ordering" $ do
      let v1 =
            object
              [ "z_key" .= ("alpha" :: T.Text)
              , "a_key" .= object ["second" .= (2 :: Int), "first" .= (1 :: Int)]
              ]
          v2 =
            object
              [ "a_key" .= object ["first" .= (1 :: Int), "second" .= (2 :: Int)]
              , "z_key" .= ("alpha" :: T.Text)
              ]
      encodeCanonicalJson v1 `shouldBe` encodeCanonicalJson v2
      let d1 = hashCanonicalValue v1
          d2 = hashCanonicalValue v2
      d1 `shouldBe` d2
      BS.length d1.unDigest256 `shouldBe` 32
      parseDigestHex (digestHex d1) `shouldBe` Right d1

    it "normalizes non-alternating sequences ([system, user, user, assistant, tool, tool, assistant, user]) deterministically" $ do
      let t1 = Just (read "2026-12-26 10:00:00 UTC" :: UTCTime)
          t2 = Just (read "2026-12-26 18:30:00 UTC" :: UTCTime)
          mkMsg role mbId complete blocks =
            CanonicalMessage
              { cmVendorMsgId = mbId
              , cmVendorParentId = Nothing
              , cmRole = role
              , cmAuthorName = Nothing
              , cmRemoteCreatedAt = t1
              , cmRemoteUpdatedAt = t1
              , cmIsComplete = complete
              , cmBlocks = blocks
              , cmVendorMeta = object ["raw_flag" .= True]
              }
          richAssistantBlocks =
            [ CanonicalBlock
                { cbKind = BlockThinking
                , cbLanguage = Nothing
                , cbTitle = Just "Extended Thinking"
                , cbBodyText = "Evaluating schema options..."
                , cbStructuredPayload = object []
                }
            , CanonicalBlock
                { cbKind = BlockArtifact
                , cbLanguage = Just "sql"
                , cbTitle = Just "001_chat_core.sql"
                , cbBodyText = "CREATE SCHEMA IF NOT EXISTS chat;"
                , cbStructuredPayload = object ["identifier" .= ("art-1" :: T.Text)]
                }
            , mkMarkdownBlock "Here is the unified schema."
            ]
          nonAlternatingMsgs =
            [ mkMsg RoleSystem (Just "sys-0") True [mkMarkdownBlock "System preamble"]
            , mkMsg RoleUser (Just "usr-1") True [mkMarkdownBlock "First prompt"]
            , mkMsg RoleUser (Just "usr-2") True [mkMarkdownBlock "Second consecutive user prompt"]
            , mkMsg RoleAssistant (Just "ast-3") True [CanonicalBlock BlockToolCall Nothing (Just "search") "" (object ["q" .= ("hasql" :: T.Text)])]
            , mkMsg RoleTool (Just "tool-4") True [CanonicalBlock BlockToolResult Nothing (Just "search") "ok-1" (object [])]
            , mkMsg RoleTool (Just "tool-5") True [CanonicalBlock BlockToolResult Nothing (Just "db") "ok-2" (object [])]
            , mkMsg RoleAssistant (Just "ast-6") True richAssistantBlocks
            , mkMsg RoleUser (Just "usr-7-unanswered") True [mkMarkdownBlock "Trailing user prompt without reply yet"]
            ]
          conv1 =
            CanonicalConversation
              { ccVendor = AnthropicClaude
              , ccVendorThreadId = "thread-uuid-001"
              , ccSourceUrl = "https://claude.ai/chat/thread-uuid-001"
              , ccTitle = "Schema Design Session"
              , ccRemoteCreatedAt = t1
              , ccRemoteUpdatedAt = t1
              , ccActiveLeafVendorId = Just "usr-7-unanswered"
              , ccMessages = nonAlternatingMsgs
              , ccConversationMeta = object ["org" .= ("fudd" :: T.Text)]
              }
          norm1 = normalizeConversation conv1

      norm1.ncMessageCount `shouldBe` 8
      map (.nmSeqNo) norm1.ncMessages `shouldBe` [0 .. 7]
      map (\nm -> nm.nmMessage.cmRole) norm1.ncMessages
        `shouldBe` [RoleSystem, RoleUser, RoleUser, RoleAssistant, RoleTool, RoleTool, RoleAssistant, RoleUser]

      -- Multi-block assistant message at index 6 gets dense 0..2 block_seq
      let ast6 = norm1.ncMessages !! 6
      map (.nbBlockSeq) ast6.nmBlocks `shouldBe` [0, 1, 2]

      -- Re-polling with updated remote/meta timestamps but identical message content preserves content_sha256
      let convSameContent =
            conv1
              { ccRemoteUpdatedAt = t2
              , ccConversationMeta = object ["org" .= ("fudd" :: T.Text), "polled_again" .= True]
              }
      (normalizeConversation convSameContent).ncContentSha256 `shouldBe` norm1.ncContentSha256

      -- Streaming completion flag change (False -> True) mutates msg_sha256 and content_sha256
      let incompleteTail =
            take 7 nonAlternatingMsgs
              <> [mkMsg RoleUser (Just "usr-7-unanswered") False [mkMarkdownBlock "Trailing user prompt without reply yet"]]
          normIncomplete = normalizeConversation (conv1 {ccMessages = incompleteTail})
      normIncomplete.ncContentSha256 `shouldNotBe` norm1.ncContentSha256
