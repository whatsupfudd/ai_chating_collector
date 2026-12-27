module Wd02d
  ( tests
  ) where

import Collector.Core.Hash (Digest256 (..), digestHex, hashRawBytes)
import Collector.Core.Model
  ( RawCaptureKind (..)
  , RawObjectRow (..)
  , allRawCaptureKinds
  )
import Collector.Core.Types
  ( AuthStatus (..)
  , CapturedWireFrame (..)
  , InterrogationBundle (..)
  , InterrogationReport (..)
  , VendorId (..)
  )
import Collector.Infra.Store.RawVault
  ( buildRawS3Key
  , captureFileExtension
  , defaultCaptureContentType
  , sanitizeKeySegment
  , serializeBundleNdjson
  , verifyFetchedBytes
  )
import Data.Aeson (Value (..), decodeStrict)
import qualified Data.ByteString as Bs
import Data.Maybe (mapMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime)
import qualified Data.UUID as UUID
import qualified S3.S3Ops as S3Ops
import S3.Types (S3Config (..), S3Conn (..), defaultS3Conf)
import Test.Hspec

sampleTime1 :: UTCTime
sampleTime1 = read "2026-12-27 06:45:00 UTC"

sampleTime2 :: UTCTime
sampleTime2 = addUTCTime 300 sampleTime1

sampleUuid :: UUID.UUID
sampleUuid =
  case UUID.fromText "11111111-2222-3333-4444-555555555555" of
    Just u -> u
    Nothing -> UUID.nil

mkSampleBundle :: UTCTime -> Int -> InterrogationBundle
mkSampleBundle capturedAt elapsedMs =
  let wf1 =
        CapturedWireFrame
          { requestIdWF = "req-1"
          , timestampWF = capturedAt
          , urlWF = "https://www.google.com/async/folif?udm=50"
          , statusWF = 200
          , mimeTypeWF = "text/html"
          , base64EncodedWF = False
          , bodyWF = ")]}'\n<div data-scope-id=\"turn\">Turn 1</div>"
          }
      wf2 =
        CapturedWireFrame
          { requestIdWF = "req-2"
          , timestampWF = addUTCTime 1 capturedAt
          , urlWF = "https://www.google.com/async/folwr?udm=50"
          , statusWF = 200
          , mimeTypeWF = "application/json"
          , base64EncodedWF = False
          , bodyWF = "{\"ok\":true}"
          }
      rep =
        InterrogationReport
          { reportTargetId = "acct-aimode-1"
          , reportVendor = GoogleAiMode
          , reportRequestedUrl = "https://www.google.com/ai"
          , reportFinalUrl = "https://www.google.com/search?udm=50&q=haskell"
          , reportPageTitle = "haskell - Google Search"
          , reportAuth = AuthOk
          , reportWireFrameCount = 2
          , reportWireBytes = 64
          , reportDomChars = 48
          , reportContentSha256 = "abcdef"
          , reportElapsedMs = elapsedMs
          , reportCapturedAt = capturedAt
          }
   in InterrogationBundle
        { bundleReport = rep
        , bundleWireFrames = [wf1, wf2]
        , bundleDomHtml = "<main id=\"rcnt\"><article>Hydrated answer</article></main>"
        , bundleDomText = "Hydrated answer"
        }

tests :: Spec
tests = describe "COL-WD02-D: minio-hs S3 Operations, Content-Addressed RawVault & Integrity" $ do
  describe "FUDD S3 connection & key layout" $ do
    it "constructs S3Conn from S3Config preserving target bucket and region" $ do
      let cfg =
            defaultS3Conf
              { user = "fudd-ak"
              , passwd = "fudd-sk"
              , host = "http://127.0.0.1:9000"
              , region = "us-east-1"
              , bucket = "fudd-chat-vault"
              }
          conn = S3Ops.makeS3Conn cfg
          retargeted = S3Ops.withBucket conn "secondary-bucket"
      conn.bucketCn `shouldBe` "fudd-chat-vault"
      retargeted.bucketCn `shouldBe` "secondary-bucket"

    it "maps every RawCaptureKind to a non-empty extension and MIME content-type" $ do
      all (not . T.null . captureFileExtension) allRawCaptureKinds `shouldBe` True
      all (not . T.null . defaultCaptureContentType) allRawCaptureKinds `shouldBe` True
      captureFileExtension CaptureNdjsonBundle `shouldBe` "ndjson"
      captureFileExtension CaptureOaiJson `shouldBe` "json"
      captureFileExtension CaptureGeminiDom `shouldBe` "html"

    it "sanitizes unsafe thread IDs and builds date-partitioned content-addressed S3 keys" $ do
      sanitizeKeySegment "  thread/with?unsafe=chars&spaces here  "
        `shouldBe` "thread_with_unsafe_chars_spaces_here"
      sanitizeKeySegment "..." `shouldBe` "_unassigned"
      T.length (sanitizeKeySegment (T.replicate 200 "a")) `shouldBe` 96

      let digest = hashRawBytes (TE.encodeUtf8 "sample-payload")
          hex = digestHex digest
          keyWithThread =
            buildRawS3Key
              OpenAiChatGpt
              sampleUuid
              (Just "conv/uuid?page=1")
              CaptureOaiJson
              sampleTime1
              digest
          keyAccountScope =
            buildRawS3Key
              AnthropicClaude
              sampleUuid
              Nothing
              CaptureDiscoveryList
              sampleTime1
              digest

      keyWithThread
        `shouldBe` ( "raw/openai-chatgpt/11111111-2222-3333-4444-555555555555/conv_uuid_page_1/2026/12/27/"
                       <> hex
                       <> ".json"
                   )
      keyAccountScope
        `shouldBe` ( "raw/anthropic-claude/11111111-2222-3333-4444-555555555555/_account/2026/12/27/"
                       <> hex
                       <> ".json"
                   )

  describe "Deterministic NDJSON bundle serialization & S3 readback verification" $ do
    it "produces identical NDJSON bytes and SHA-256 across polls when wire/DOM content is unchanged" $ do
      let b1 = mkSampleBundle sampleTime1 240
          b2 = mkSampleBundle sampleTime2 915
          nd1 = serializeBundleNdjson b1
          nd2 = serializeBundleNdjson b2
      nd1 `shouldBe` nd2
      hashRawBytes nd1 `shouldBe` hashRawBytes nd2

      let rawLines = filter (not . Bs.null) (Bs.split 10 nd1)
          parsedValues = mapMaybe decodeStrict rawLines :: [Value]
      length rawLines `shouldBe` 3
      length parsedValues `shouldBe` 3

    it "validates matching S3 readback bytes and detects size or SHA-256 corruption" $ do
      let payload = TE.encodeUtf8 "immutable raw wire capture bytes"
          digest = hashRawBytes payload
          row =
            RawObjectRow
              { rorUid = 10
              , rorEid = sampleUuid
              , rorAccountUid = 1
              , rorVendorThreadId = Just "t-1"
              , rorCaptureKind = CaptureNdjsonBundle
              , rorContentType = "application/x-ndjson"
              , rorS3Bucket = "fudd-ai-chats"
              , rorS3Key = "raw/probe/key.ndjson"
              , rorSha256 = digest.unDigest256
              , rorByteSize = fromIntegral (Bs.length payload)
              , rorCapturedAt = sampleTime1
              }

      verifyFetchedBytes row payload `shouldBe` Right ()

      case verifyFetchedBytes row (payload <> TE.encodeUtf8 "!") of
        Left err -> T.unpack err `shouldContain` "byte size mismatch"
        Right () -> expectationFailure "Expected byte size mismatch error"

      let tampered = TE.encodeUtf8 "Immutable raw wire capture bytes"
      Bs.length tampered `shouldBe` Bs.length payload
      case verifyFetchedBytes row tampered of
        Left err -> T.unpack err `shouldContain` "SHA-256 integrity mismatch"
        Right () -> expectationFailure "Expected SHA-256 integrity mismatch error"