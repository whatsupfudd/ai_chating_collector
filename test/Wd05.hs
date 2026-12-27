module Wd05
  ( tests
  ) where

import Collector.Core.Model
  ( BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , MessageRole (..)
  )
import Collector.Core.Types (VendorId (..))
import Collector.Vendors.Anthropic.Claude.Driver (selectClaudeCandidates)
import Collector.Vendors.Anthropic.Claude.Linearizer
  ( extractAntArtifacts
  , linearizeClaudeConversation
  )
import Collector.Vendors.Anthropic.Claude.Types
  ( ClaudeThreadSummary (..)
  , claudeSentinelRootUuid
  , isSentinelRootUuid
  )
import Collector.Vendors.Anthropic.Claude.WireParser
  ( parseClaudeConversationBytes
  , parseClaudeExportOrSingleBytes
  , parseClaudeListBytes
  , parseClaudeOrgsBytes
  , serializeClaudeRawJson
  )
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime)
import Test.Hspec

sampleClaudeTreeJson :: Text -> BL.ByteString
sampleClaudeTreeJson activeLeaf =
  encode $
    object
      [ "uuid" .= ("aaaaaaaa-1111-4222-8333-000000000001" :: Text)
      , "name" .= ("Claude Architecture Review" :: Text)
      , "created_at" .= ("2026-12-27T09:00:00Z" :: Text)
      , "updated_at" .= ("2026-12-27T09:05:00Z" :: Text)
      , "current_leaf_message_uuid" .= activeLeaf
      , "chat_messages"
          .= [ object
                 [ "uuid" .= ("c-m1" :: Text)
                 , "parent_message_uuid" .= claudeSentinelRootUuid
                 , "sender" .= ("human" :: Text)
                 , "text" .= ("Design an artifact for our SQL schema." :: Text)
                 , "created_at" .= ("2026-12-27T09:00:05Z" :: Text)
                 , "updated_at" .= ("2026-12-27T09:00:05Z" :: Text)
                 , "attachments"
                     .= [ object
                            [ "file_name" .= ("notes.md" :: Text)
                            , "file_type" .= ("text/markdown" :: Text)
                            , "file_size" .= (128 :: Int)
                            , "extracted_content" .= ("# Notes" :: Text)
                            ]
                        ]
                 ]
             , object
                 [ "uuid" .= ("c-m2-branch-a" :: Text)
                 , "parent_message_uuid" .= ("c-m1" :: Text)
                 , "sender" .= ("assistant" :: Text)
                 , "text" .= ("" :: Text)
                 , "created_at" .= ("2026-12-27T09:01:00Z" :: Text)
                 , "updated_at" .= ("2026-12-27T09:01:00Z" :: Text)
                 , "content"
                     .= [ object
                            [ "type" .= ("thinking" :: Text)
                            , "summary" .= ("Planning SQL" :: Text)
                            , "thinking" .= ("Considering normalized tables..." :: Text)
                            ]
                        , object
                            [ "type" .= ("tool_use" :: Text)
                            , "id" .= ("tu-1" :: Text)
                            , "name" .= ("artifacts" :: Text)
                            , "input"
                                .= object
                                  [ "id" .= ("schema-art" :: Text)
                                  , "title" .= ("Chat Schema DDL" :: Text)
                                  , "language" .= ("sql" :: Text)
                                  , "type" .= ("application/vnd.ant.code" :: Text)
                                  , "content" .= ("CREATE SCHEMA IF NOT EXISTS chat;" :: Text)
                                  ]
                            ]
                        , object
                            [ "type" .= ("tool_use" :: Text)
                            , "id" .= ("tu-2" :: Text)
                            , "name" .= ("web_search" :: Text)
                            , "input" .= object ["query" .= ("hasql-th" :: Text)]
                            ]
                        , object
                            [ "type" .= ("tool_result" :: Text)
                            , "name" .= ("web_search" :: Text)
                            , "is_error" .= False
                            , "content" .= ("Found hasql-th docs." :: Text)
                            ]
                        , object
                            [ "type" .= ("text" :: Text)
                            , "text" .= ("Here is the unified schema artifact." :: Text)
                            ]
                        ]
                 ]
             , object
                 [ "uuid" .= ("c-m2-branch-b" :: Text)
                 , "parent_message_uuid" .= ("c-m1" :: Text)
                 , "sender" .= ("assistant" :: Text)
                 , "text" .= ("Intro prose.\n<antArtifact identifier=\"inline-1\" type=\"text/markdown\" language=\"markdown\" title=\"Inline Doc\"># Artifact Body</antArtifact>\nClosing note." :: Text)
                 , "created_at" .= ("2026-12-27T09:04:00Z" :: Text)
                 , "updated_at" .= ("2026-12-27T09:04:00Z" :: Text)
                 ]
             ]
      ]

tests :: Spec
tests = describe "COL-WD05: Anthropic Claude Wire Parser, Tree Linearizer & Watermark Skip" $ do
  describe "Sentinel root normalization, content[] blocks & <antArtifact> extraction" $ do
    it "normalizes Claude sentinel root UUID and decodes thinking, artifact tool_use, tool_call, tool_result, text, and attachments" $ do
      isSentinelRootUuid claudeSentinelRootUuid `shouldBe` True
      isSentinelRootUuid "c-m1" `shouldBe` False

      let raw = BL.toStrict (sampleClaudeTreeJson "c-m2-branch-a")
      serializeClaudeRawJson raw `shouldBe` serializeClaudeRawJson raw
      case parseClaudeConversationBytes raw of
        Left err -> expectationFailure (T.unpack err)
        Right wire -> do
          let conv = linearizeClaudeConversation "https://claude.ai/chat/1" wire
          conv.ccVendor `shouldBe` AnthropicClaude
          conv.ccTitle `shouldBe` "Claude Architecture Review"
          map (.cmRole) conv.ccMessages `shouldBe` [RoleUser, RoleAssistant]
          map (.cmVendorMsgId) conv.ccMessages `shouldBe` [Just "c-m1", Just "c-m2-branch-a"]
          (head conv.ccMessages).cmVendorParentId `shouldBe` Nothing
          map (.cbKind) (head conv.ccMessages).cmBlocks `shouldBe` [BlockMarkdown, BlockMediaPointer]
          map (.cbKind) (conv.ccMessages !! 1).cmBlocks
            `shouldBe` [BlockThinking, BlockArtifact, BlockToolCall, BlockToolResult, BlockMarkdown]

    it "extracts inline <antArtifact> XML tags on sibling branch B into ordered Markdown + Artifact blocks" $ do
      let inlineBlocks =
            extractAntArtifacts
              "Before text\n<antArtifact identifier=\"a1\" language=\"haskell\" title=\"Demo\">module Demo where</antArtifact>\nAfter text"
      map (.cbKind) inlineBlocks `shouldBe` [BlockMarkdown, BlockArtifact, BlockMarkdown]
      (inlineBlocks !! 1).cbTitle `shouldBe` Just "Demo"
      (inlineBlocks !! 1).cbLanguage `shouldBe` Just "haskell"

      case parseClaudeConversationBytes (BL.toStrict (sampleClaudeTreeJson "c-m2-branch-b")) of
        Left err -> expectationFailure (T.unpack err)
        Right wire -> do
          let conv = linearizeClaudeConversation "https://claude.ai/chat/1" wire
          map (.cmVendorMsgId) conv.ccMessages `shouldBe` [Just "c-m1", Just "c-m2-branch-b"]
          map (.cbKind) (conv.ccMessages !! 1).cmBlocks `shouldBe` [BlockMarkdown, BlockArtifact, BlockMarkdown]

  describe "Org/list decoding, export arrays & ISO updated_at watermark skip" $ do
    it "parses /api/organizations, /chat_conversations, and official conversations.json export arrays" $ do
      let orgsJson = BL.toStrict (encode [object ["uuid" .= ("org-1" :: Text), "name" .= ("FUDD Org" :: Text)]])
          listJson =
            BL.toStrict $
              encode
                [ object
                    [ "uuid" .= ("t-1" :: Text)
                    , "name" .= ("Thread 1" :: Text)
                    , "created_at" .= ("2026-12-27T09:00:00Z" :: Text)
                    , "updated_at" .= ("2026-12-27T09:10:00Z" :: Text)
                    ]
                ]
          exportArr = "[" <> BL.toStrict (sampleClaudeTreeJson "c-m2-branch-a") <> "]"

      case parseClaudeOrgsBytes orgsJson of
        Left err -> expectationFailure (T.unpack err)
        Right orgs -> length orgs `shouldBe` 1

      case parseClaudeListBytes listJson of
        Left err -> expectationFailure (T.unpack err)
        Right items -> length items `shouldBe` 1

      case parseClaudeExportOrSingleBytes exportArr of
        Left err -> expectationFailure (T.unpack err)
        Right convs -> length convs `shouldBe` 1

    it "skips unchanged Claude conversations via ISO-8601 updated_at with zero navigation" $ do
      let t1 = read "2026-12-27 09:00:00 UTC" :: UTCTime
          t2 = addUTCTime 120 t1
          known =
            Map.fromList
              [ ("same-id", Just t1)
              , ("modified-id", Just t1)
              ]
          discovered =
            [ ClaudeThreadSummary "same-id" (Just "org-1") "https://claude.ai/chat/same-id" "Same" (Just t1) (Just t1)
            , ClaudeThreadSummary "modified-id" (Just "org-1") "https://claude.ai/chat/modified-id" "Mod" (Just t1) (Just t2)
            , ClaudeThreadSummary "new-id" (Just "org-1") "https://claude.ai/chat/new-id" "New" (Just t2) (Just t2)
            ]
          (cands, skipped) = selectClaudeCandidates known discovered
      map (.ctsThreadId) skipped `shouldBe` ["same-id"]
      map (.ctsThreadId) cands `shouldBe` ["modified-id", "new-id"]
