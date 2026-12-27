module Wd03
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
import Collector.Infra.Html.DomAst (aiModePrunePolicy)
import Collector.Infra.Html.Markdown (htmlTagsToMarkdown)
import Collector.Infra.Html.WireDecode
  ( cleanGoogleHref
  , decodeBase64Lenient
  , extractUrlQueryParam
  , stripXssiPrefix
  , unescapeJsHtml
  )
import Collector.Vendors.Google.AiMode.Decoder
  ( decodeFramesToConversation
  , decodeNdjsonToConversations
  , deriveAiModeThreadId
  , serializeAiModeFramesNdjson
  )
import Collector.Vendors.Google.AiMode.Driver (selectAiModeCandidates)
import Collector.Vendors.Google.AiMode.Types
  ( AiModeCaptureFrame (..)
  , AiModeSidebarThread (..)
  )
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Text.HTML.TagSoup (parseTags)
import Test.Hspec

sampleHydratedDomHtml :: Text
sampleHydratedDomHtml =
  T.unlines
    [ "<main id='rcnt'>"
    , "  <div data-scope-id='turn' jsuid='resp_1001'>"
    , "    <div jsname='y5v2y'>Explain STM in Haskell</div>"
    , "    <div class='Zkbeff' data-subtree='aimc'>"
    , "      <div data-container-id='main-col'>"
    , "        <p><strong>STM</strong> provides composable atomic transactions.</p>"
    , "        <table><tr><th>Type</th><th>Role</th></tr><tr><td><code>TVar</code></td><td>Mutable cell</td></tr></table>"
    , "        <pre><code class='language-haskell'>atomically (readTVar v)</code></pre>"
    , "        <math display='block'><annotation encoding='application/x-tex'>E = mc^2</annotation></math>"
    , "        <button aria-label='Copy'>Copy</button>"
    , "        <span class='Wg1cdb'>Citation Pill Noise</span>"
    , "      </div>"
    , "      <div data-container-id='rhs-col'>"
    , "        <div data-crb-el='kXllB'><a href='https://www.google.com/url?q=https%3A%2F%2Fhackage.haskell.org%2Fpackage%2Fstm&sa=U' aria-label='stm package on Hackage'>stm</a></div>"
    , "      </div>"
    , "    </div>"
    , "  </div>"
    , "  <div data-scope-id='turn' jsuid='resp_1002'>"
    , "    <div jsname='y5v2y'>Trailing unanswered user prompt</div>"
    , "  </div>"
    , "</main>"
    ]

tests :: Spec
tests = describe "COL-WD03: Google Search AI Mode HTML/Wire Recovery, Decoder & Incremental Selection" $ do
  describe "Recovered WireDecode utilities (from single/Logic/Ingest.hs)" $ do
    it "strips XSSI prefixes, decodes Base64, unescapes JS unicode/surrogate pairs, and unwraps Google redirect URLs" $ do
      stripXssiPrefix ")]}'\n{\"ok\":true}" `shouldBe` "{\"ok\":true}"
      decodeBase64Lenient "SGVsbG8gRlVERA==" `shouldBe` BS8.pack "Hello FUDD"
      unescapeJsHtml "\\u003cdiv\\u003e\\uD83D\\uDE80\\u003c/div\\u003e" `shouldBe` "<div>\x1F680</div>"
      extractUrlQueryParam "q" "https://www.google.com/search?udm=50&q=haskell+stm#top" `shouldBe` Just "haskell stm"
      cleanGoogleHref "https://www.google.com/url?q=https%3A%2F%2Fexample.com%2Fdoc&sa=U" `shouldBe` "https://example.com/doc"

  describe "Recovered DOM AST & GFM/LaTeX Markdown renderer" $ do
    it "renders GFM tables, language-tagged fenced code, block LaTeX, and prunes AI Mode UI chrome" $ do
      let md = htmlTagsToMarkdown (aiModePrunePolicy True) (parseTags sampleHydratedDomHtml)
      T.unpack md `shouldContain` "**STM** provides composable atomic transactions."
      T.unpack md `shouldContain` "| Type | Role |"
      T.unpack md `shouldContain` "| `TVar` | Mutable cell |"
      T.unpack md `shouldContain` "```haskell\natomically (readTVar v)\n```"
      T.unpack md `shouldContain` "\n$E = mc^2$\n"
      T.unpack md `shouldNotContain` "Citation Pill Noise"

  describe "AI Mode multi-frame reconciliation & non-alternating CanonicalConversation mapping" $ do
    it "decodes hydrated DOM + structured BlockSources and preserves trailing unanswered user turns" $ do
      let domFrame =
            AiModeCaptureFrame
              { amfSessionId = "aimode-test-1"
              , amfTs = "2026-12-27T08:00:00Z"
              , amfKind = "dom_snapshot"
              , amfUrl = Just "https://www.google.com/search?udm=50&q=Explain+STM&mstk=abc123"
              , amfBody = Just sampleHydratedDomHtml
              , amfStatus = Just 200
              , amfMimeType = Just "text/html"
              , amfBase64Encoded = Just False
              , amfError = Nothing
              }
          mbConv =
            decodeFramesToConversation
              "aimode-test-1"
              "https://www.google.com/search?udm=50&q=Explain+STM&mstk=abc123"
              "STM Discussion"
              [domFrame]
      case mbConv of
        Nothing -> expectationFailure "Expected decoded CanonicalConversation"
        Just conv -> do
          conv.ccVendor `shouldBe` GoogleAiMode
          conv.ccTitle `shouldBe` "STM Discussion"
          map (.cmRole) conv.ccMessages `shouldBe` [RoleUser, RoleAssistant, RoleUser]
          let astBlocks = (conv.ccMessages !! 1).cmBlocks
          map (.cbKind) astBlocks `shouldBe` [BlockMarkdown, BlockSources]
          T.unpack ((astBlocks !! 1).cbBodyText) `shouldContain` "https://hackage.haskell.org/package/stm"

    it "reconciles progressive /async/folif wire frames with hydrated DOM snapshots and round-trips NDJSON" $ do
      let wireFrame =
            AiModeCaptureFrame
              { amfSessionId = "sess-wire-1"
              , amfTs = "2026-12-27T08:00:01Z"
              , amfKind = "wire"
              , amfUrl = Just "https://www.google.com/async/folif?udm=50&q=What+is+FUDD"
              , amfBody =
                  Just
                    ")]}\'\n<div data-scope-id=\"turn\" jsuid=\"r_1\"><div data-subtree=\"aimc\"><div data-container-id=\"main-col\"><p>FUDD is a calm software stack.</p></div></div></div>"
              , amfStatus = Just 200
              , amfMimeType = Just "text/html"
              , amfBase64Encoded = Just False
              , amfError = Nothing
              }
          nd1 = serializeAiModeFramesNdjson [wireFrame]
          nd2 = serializeAiModeFramesNdjson [wireFrame {amfTs = "2026-12-27T09:15:00Z"}]
      -- Canonical NDJSON ignores volatile capture timestamps for S3 SHA-256 deduplication
      nd1 `shouldBe` nd2
      case decodeNdjsonToConversations nd1 of
        [conv] -> do
          length conv.ccMessages `shouldBe` 2
          map (.cmRole) conv.ccMessages `shouldBe` [RoleUser, RoleAssistant]
        other -> expectationFailure ("Expected 1 conversation, got " <> show (length other))

    it "derives stable thread IDs from URL parameters and applies top-K + unseen incremental selection" $ do
      let u1 = "https://www.google.com/search?udm=50&q=haskell&mstk=token-xyz&extra=1"
          u2 = "https://www.google.com/search?udm=50&q=haskell&mstk=token-xyz&extra=2"
      deriveAiModeThreadId u1 `shouldBe` deriveAiModeThreadId u2

      let threads =
            [ AiModeSidebarThread "t1" "https://google.com/1" "T1" 1
            , AiModeSidebarThread "t2" "https://google.com/2" "T2" 2
            , AiModeSidebarThread "t3" "https://google.com/3" "T3" 3
            , AiModeSidebarThread "t4" "https://google.com/4" "T4" 4
            ]
          known = Set.fromList ["t1", "t2", "t3"]
          (cands, skipped) = selectAiModeCandidates 2 known threads
      -- Top 2 (t1, t2) always inspected + unseen older thread (t4); already-known older thread (t3) skipped
      map (.amstThreadId) cands `shouldBe` ["t1", "t2", "t4"]
      map (.amstThreadId) skipped `shouldBe` ["t3"]
