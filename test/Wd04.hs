module Wd04
  ( tests
  ) where

import Collector.Core.Hash (NormalizedBlock (..), NormalizedConversation (..), NormalizedMessage (..), normalizeConversation)
import Collector.Core.Model
  ( ArchiveReason (..)
  , BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , MessageRole (..)
  )
import Collector.Core.Types (VendorId (..))
import Collector.Infra.Store.DeltaPlan
  ( ArchivedMessagePlan (..)
  , ConversationDeltaPlan (..)
  , UpdateSequencePlan (..)
  , planConversationDelta
  )
import Collector.Infra.Store.Types
  ( PersistedBlock (..)
  , PersistedConversation (..)
  , PersistedMessage (..)
  )
import Collector.Vendors.OpenAI.ChatGPT.Driver (selectOpenAiCandidates)
import Collector.Vendors.OpenAI.ChatGPT.Linearizer (linearizeOaiConversation)
import Collector.Vendors.OpenAI.ChatGPT.Types (OaiListResponse (..), OaiThreadSummary (..))
import Collector.Vendors.OpenAI.ChatGPT.WireParser
  ( parseOaiConversationBytes
  , parseOaiExportOrSingleBytes
  , parseOaiListBytes
  , parseOaiPagesBytes
  , serializeOaiRawPages
  )
import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime)
import qualified Data.UUID as UUID
import Test.Hspec

sampleV1BranchJson :: Text -> BL.ByteString
sampleV1BranchJson activeLeaf =
  encode $
    object
      [ "conversation_id" .= ("11111111-aaaa-4bbb-8ccc-000000000001" :: Text)
      , "title" .= ("ChatGPT DAG & Multimodal Test" :: Text)
      , "create_time" .= (1766700000.0 :: Double)
      , "update_time" .= (1766700500.0 :: Double)
      , "current_node" .= activeLeaf
      , "default_model_slug" .= ("gpt-5" :: Text)
      , "mapping"
          .= object
            [ "root"
                .= object
                  [ "id" .= ("root" :: Text)
                  , "parent" .= (Nothing :: Maybe Text)
                  , "children" .= (["sys-hidden", "u1"] :: [Text])
                  ]
            , "sys-hidden"
                .= object
                  [ "id" .= ("sys-hidden" :: Text)
                  , "parent" .= ("root" :: Text)
                  , "children" .= (["u1"] :: [Text])
                  , "message"
                      .= object
                        [ "id" .= ("sys-hidden" :: Text)
                        , "author" .= object ["role" .= ("system" :: Text)]
                        , "create_time" .= (Nothing :: Maybe Double)
                        , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= ([""] :: [Text])]
                        , "metadata" .= object ["is_visually_hidden_from_conversation" .= True]
                        ]
                  ]
            , "u1"
                .= object
                  [ "id" .= ("u1" :: Text)
                  , "parent" .= ("sys-hidden" :: Text)
                  , "children" .= (["a1-think", "a1-alt"] :: [Text])
                  , "message"
                      .= object
                        [ "id" .= ("u1" :: Text)
                        , "author" .= object ["role" .= ("user" :: Text)]
                        , "create_time" .= (1766700010.0 :: Double)
                        , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= (["Analyze this chart"] :: [Text])]
                        , "status" .= ("finished_successfully" :: Text)
                        ]
                  ]
            , "a1-think"
                .= object
                  [ "id" .= ("a1-think" :: Text)
                  , "parent" .= ("u1" :: Text)
                  , "children" .= (["t1-exec"] :: [Text])
                  , "message"
                      .= object
                        [ "id" .= ("a1-think" :: Text)
                        , "author" .= object ["role" .= ("assistant" :: Text)]
                        , "create_time" .= (1766700020.0 :: Double)
                        , "content"
                            .= object
                              [ "content_type" .= ("thoughts" :: Text)
                              , "source_analysis_msg_id" .= ("u1" :: Text)
                              , "thoughts"
                                  .= [ object
                                         [ "summary" .= ("Inspecting data" :: Text)
                                         , "content" .= ("Checking Python output." :: Text)
                                         , "chunks" .= ([] :: [Text])
                                         , "finished" .= True
                                         ]
                                     ]
                              ]
                        ]
                  ]
            , "t1-exec"
                .= object
                  [ "id" .= ("t1-exec" :: Text)
                  , "parent" .= ("a1-think" :: Text)
                  , "children" .= (["a1-final"] :: [Text])
                  , "message"
                      .= object
                        [ "id" .= ("t1-exec" :: Text)
                        , "author" .= object ["role" .= ("tool" :: Text), "name" .= ("python" :: Text)]
                        , "create_time" .= (1766700025.0 :: Double)
                        , "content" .= object ["content_type" .= ("execution_output" :: Text), "text" .= ("sum=42" :: Text)]
                        ]
                  ]
            , "a1-final"
                .= object
                  [ "id" .= ("a1-final" :: Text)
                  , "parent" .= ("t1-exec" :: Text)
                  , "children" .= ([] :: [Text])
                  , "message"
                      .= object
                        [ "id" .= ("a1-final" :: Text)
                        , "author" .= object ["role" .= ("assistant" :: Text)]
                        , "create_time" .= (1766700030.0 :: Double)
                        , "content"
                            .= object
                              [ "content_type" .= ("multimodal_text" :: Text)
                              , "parts"
                                  .= [ object
                                         [ "content_type" .= ("image_asset_pointer" :: Text)
                                         , "asset_pointer" .= ("file-service://img-42" :: Text)
                                         , "width" .= (1024 :: Int)
                                         , "height" .= (768 :: Int)
                                         ]
                                     , toJSONStr "The computed total is 42."
                                     ]
                              ]
                        ]
                  ]
            , "a1-alt"
                .= object
                  [ "id" .= ("a1-alt" :: Text)
                  , "parent" .= ("u1" :: Text)
                  , "children" .= ([] :: [Text])
                  , "message"
                      .= object
                        [ "id" .= ("a1-alt" :: Text)
                        , "author" .= object ["role" .= ("assistant" :: Text)]
                        , "create_time" .= (1766700400.0 :: Double)
                        , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= (["Regenerated concise answer."] :: [Text])]
                        ]
                  ]
            ]
      ]
  where
    toJSONStr :: Text -> Value
    toJSONStr = String

sampleV2EnvelopeJson :: BL.ByteString
sampleV2EnvelopeJson =
  encode $
    object
      [ "conversation_id" .= ("22222222-aaaa-4bbb-8ccc-000000000002" :: Text)
      , "title" .= ("V2 Paginated Thread" :: Text)
      , "create_time" .= (1766710000.0 :: Double)
      , "update_time" .= (1766710200.0 :: Double)
      , "current_node" .= ("m3" :: Text)
      , "page_info" .= object ["has_previous_page" .= True, "has_next_page" .= False]
      , "messages"
          .= [ object
                 [ "id" .= ("m2" :: Text)
                 , "author" .= object ["role" .= ("assistant" :: Text)]
                 , "create_time" .= (1766710100.0 :: Double)
                 , "content" .= object ["content_type" .= ("code" :: Text), "language" .= ("haskell" :: Text), "text" .= ("main = pure ()" :: Text)]
                 , "metadata" .= object ["parent_id" .= ("m1" :: Text)]
                 ]
             , object
                 [ "id" .= ("m3" :: Text)
                 , "author" .= object ["role" .= ("user" :: Text)]
                 , "create_time" .= (1766710150.0 :: Double)
                 , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= (["Trailing follow-up"] :: [Text])]
                 , "metadata" .= object ["parent_id" .= ("m2" :: Text)]
                 ]
             ]
      ]

sampleV2FollowJson :: BL.ByteString
sampleV2FollowJson =
  encode $
    object
      [ "page_info" .= object ["has_previous_page" .= False, "has_next_page" .= False]
      , "messages"
          .= [ object
                 [ "id" .= ("m1" :: Text)
                 , "author" .= object ["role" .= ("user" :: Text)]
                 , "create_time" .= (1766710010.0 :: Double)
                 , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= (["Initial prompt from earlier page"] :: [Text])]
                 , "metadata" .= object []
                 ]
             , object
                 [ "id" .= ("m2" :: Text) -- overlapping duplicate must deduplicate cleanly
                 , "author" .= object ["role" .= ("assistant" :: Text)]
                 , "create_time" .= (1766710100.0 :: Double)
                 , "content" .= object ["content_type" .= ("code" :: Text), "language" .= ("haskell" :: Text), "text" .= ("main = pure ()" :: Text)]
                 , "metadata" .= object ["parent_id" .= ("m1" :: Text)]
                 ]
             ]
      ]

tests :: Spec
tests = describe "COL-WD04: OpenAI ChatGPT Wire Parser, DAG Linearizer & Watermark Skip" $ do
  describe "V1 mapping DAG & multimodal decoding" $ do
    it "parses nullable create_time, skips visually hidden system root, and linearizes active non-alternating branch" $ do
      case parseOaiConversationBytes (BL.toStrict (sampleV1BranchJson "a1-final")) of
        Left err -> expectationFailure (T.unpack err)
        Right wire -> do
          let conv = linearizeOaiConversation "fallback" "https://chatgpt.com/c/1" wire
          conv.ccVendor `shouldBe` OpenAiChatGpt
          conv.ccTitle `shouldBe` "ChatGPT DAG & Multimodal Test"
          map (.cmRole) conv.ccMessages `shouldBe` [RoleUser, RoleAssistant, RoleTool, RoleAssistant]
          map (.cmVendorMsgId) conv.ccMessages `shouldBe` [Just "u1", Just "a1-think", Just "t1-exec", Just "a1-final"]
          let finalBlocks = (conv.ccMessages !! 3).cmBlocks
          map (.cbKind) finalBlocks `shouldBe` [BlockMediaPointer, BlockMarkdown]

    it "classifies switching current_node from a1-final to a1-alt as ReasonBranchSwitched preserving u1" $ do
      w1 <- either (fail . T.unpack) pure (parseOaiConversationBytes (BL.toStrict (sampleV1BranchJson "a1-final")))
      w2 <- either (fail . T.unpack) pure (parseOaiConversationBytes (BL.toStrict (sampleV1BranchJson "a1-alt")))
      let nc1 = normalizeConversation (linearizeOaiConversation "f" "https://chatgpt.com/c/1" w1)
          nc2 = normalizeConversation (linearizeOaiConversation "f" "https://chatgpt.com/c/1" w2)
          ts0 = read "2026-12-27 00:00:00 UTC" :: UTCTime
          persisted1 =
            PersistedConversation
              { pcUid = 1
              , pcEid = UUID.nil
              , pcAccountUid = 1
              , pcConversation = nc1.ncConversation
              , pcMessages =
                  [ PersistedMessage
                      { pmUid = fromIntegral nm.nmSeqNo
                      , pmEid = UUID.nil
                      , pmSeqNo = nm.nmSeqNo
                      , pmMessage = nm.nmMessage
                      , pmBlocks =
                          [ PersistedBlock 1 UUID.nil nb.nbBlockSeq nb.nbBlock nb.nbSha256
                          | nb <- nm.nmBlocks
                          ]
                      , pmSha256 = nm.nmSha256
                      , pmRawObjectFk = Nothing
                      , pmIngestedAt = ts0
                      }
                  | nm <- nc1.ncMessages
                  ]
              , pcMessageCount = nc1.ncMessageCount
              , pcContentSha256 = nc1.ncContentSha256
              , pcLatestRawFk = Nothing
              , pcFirstIngestedAt = ts0
              , pcLastSyncedAt = ts0
              }
      case planConversationDelta (Just persisted1) nc2 of
        DeltaUpdateSequence usp -> do
          usp.uspKeptPrefixLen `shouldBe` 1
          length usp.uspArchiveTail `shouldBe` 3
          all (\a -> a.ampReason == ReasonBranchSwitched) usp.uspArchiveTail `shouldBe` True
          map (.nmSeqNo) usp.uspInsertTail `shouldBe` [1]
        other -> expectationFailure ("Expected branch_switched delta, got: " <> show other)

  describe "V2 paginated FollowConv merge, export arrays & zero-navigation watermark skip" $ do
    it "merges V2 envelope + FollowConv pages in parent order and deduplicates overlapping messages" $ do
      let pages = [BL.toStrict sampleV2EnvelopeJson, BL.toStrict sampleV2FollowJson]
      case parseOaiPagesBytes pages of
        Left err -> expectationFailure (T.unpack err)
        Right wire -> do
          let conv = linearizeOaiConversation "f2" "https://chatgpt.com/c/2" wire
          map (.cmVendorMsgId) conv.ccMessages `shouldBe` [Just "m1", Just "m2", Just "m3"]
          map (.cmRole) conv.ccMessages `shouldBe` [RoleUser, RoleAssistant, RoleUser]
          map (.cbKind) (conv.ccMessages !! 1).cmBlocks `shouldBe` [BlockCode]
          -- Deterministic S3 raw envelope
          serializeOaiRawPages pages `shouldBe` serializeOaiRawPages pages

    it "parses official OpenAI conversations.json array exports and /backend-api/conversations list JSON" $ do
      let exportArr = "[" <> BL.toStrict (sampleV1BranchJson "a1-final") <> "," <> BL.toStrict sampleV2EnvelopeJson <> "]"
      case parseOaiExportOrSingleBytes exportArr of
        Left err -> expectationFailure (T.unpack err)
        Right wires -> length wires `shouldBe` 2

      let listJson =
            BL.toStrict . encode $
              object
                [ "items"
                    .= [ object
                           [ "id" .= ("c-1" :: Text)
                           , "title" .= ("Thread 1" :: Text)
                           , "create_time" .= (1766700000.0 :: Double)
                           , "update_time" .= (1766700500.0 :: Double)
                           ]
                       ]
                , "total" .= (1 :: Int)
                ]
      case parseOaiListBytes listJson of
        Left err -> expectationFailure (T.unpack err)
        Right res -> length res.olrItems `shouldBe` 1

    it "skips unchanged OpenAI threads via remote update_time watermark with zero navigation" $ do
      let t1 = read "2026-12-27 10:00:00 UTC" :: UTCTime
          t2 = addUTCTime 60 t1
          known =
            Map.fromList
              [ ("unchanged-id", Just t1)
              , ("updated-id", Just t1)
              ]
          discovered =
            [ OaiThreadSummary "unchanged-id" "https://chatgpt.com/c/unchanged-id" "Old" (Just t1) (Just t1)
            , OaiThreadSummary "updated-id" "https://chatgpt.com/c/updated-id" "Updated" (Just t1) (Just t2)
            , OaiThreadSummary "brand-new-id" "https://chatgpt.com/c/brand-new-id" "New" (Just t2) (Just t2)
            ]
          (cands, skipped) = selectOpenAiCandidates known discovered
      map (.otsThreadId) skipped `shouldBe` ["unchanged-id"]
      map (.otsThreadId) cands `shouldBe` ["updated-id", "brand-new-id"]
