{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Test.FixtureServer
  ( FixtureEndpoint (..)
  , withFixtureServerPlan
  , withAiModeFixtureServerPlan
  , withFixtureServer
  , fixtureApp
  , expectedFixtureConversationId
  , expectedOaiThread1Uuid
  , expectedOaiThread2Uuid
  , expectedClaudeOrgUuid
  , expectedClaudeThread1Uuid
  , expectedClaudeThread2Uuid
  ) where

import Collector.Infra.Browser.Endpoint (FixturePlan (..), formatUrlHost)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar)
import qualified Control.Exception as Cexc
import Control.Monad (void)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types (hContentType, status200, status404)
import qualified Network.Socket as Sock
import Network.Wai (Application, pathInfo, queryString, responseLBS)
import qualified Network.Wai.Handler.Warp as Warp

data FixtureEndpoint = FixtureEndpoint
  { feBindHost :: Text
  , feAdvertisedHost :: Text
  , fePort :: Int
  , feBaseUrl :: Text
  }
  deriving stock (Eq, Show)

expectedFixtureConversationId :: Text
expectedFixtureConversationId = "conv-wd01-001"

expectedOaiThread1Uuid :: Text
expectedOaiThread1Uuid = "11111111-4444-4bbb-8ccc-000000000001"

expectedOaiThread2Uuid :: Text
expectedOaiThread2Uuid = "22222222-4444-4bbb-8ccc-000000000002"

expectedClaudeOrgUuid :: Text
expectedClaudeOrgUuid = "org-0000-4444-8888-000000000001"

expectedClaudeThread1Uuid :: Text
expectedClaudeThread1Uuid = "aaaaaaaa-4444-4bbb-8ccc-000000000001"

expectedClaudeThread2Uuid :: Text
expectedClaudeThread2Uuid = "bbbbbbbb-4444-4bbb-8ccc-000000000002"

withFixtureServer :: (Int -> IO a) -> IO a
withFixtureServer action =
  withFixtureServerPlan (FixturePlan "127.0.0.1" "127.0.0.1" 0) $ \fe ->
    action fe.fePort

withFixtureServerPlan :: FixturePlan -> (FixtureEndpoint -> IO a) -> IO a
withFixtureServerPlan plan action = do
  revVar <- newTVarIO (1 :: Int)
  withAiModeFixtureServerPlan revVar plan action

withAiModeFixtureServerPlan :: TVar Int -> FixturePlan -> (FixtureEndpoint -> IO a) -> IO a
withAiModeFixtureServerPlan revVar plan action =
  Cexc.bracket openFixtureSocket closeFixtureSocket $ \(sock, actualPort) -> do
    let baseUrl =
          "http://"
            <> formatUrlHost plan.fpAdvertisedHost
            <> ":"
            <> T.pack (show actualPort)
        endpoint =
          FixtureEndpoint
            { feBindHost = plan.fpBindHost
            , feAdvertisedHost = plan.fpAdvertisedHost
            , fePort = actualPort
            , feBaseUrl = baseUrl
            }
    withAsync (Warp.runSettingsSocket Warp.defaultSettings sock (fixtureAppWithRev revVar)) $ \_ ->
      action endpoint
  where
    openFixtureSocket :: IO (Sock.Socket, Int)
    openFixtureSocket = do
      let hints =
            Sock.defaultHints
              { Sock.addrFlags = [Sock.AI_PASSIVE]
              , Sock.addrSocketType = Sock.Stream
              }
          bindHostStr = T.unpack plan.fpBindHost
          portStr = show (max 0 plan.fpRequestedPort)
      infos <- Sock.getAddrInfo (Just hints) (Just bindHostStr) (Just portStr)
      ai <-
        case infos of
          [] -> fail ("Unable to bind FixtureServer on " <> bindHostStr <> ":" <> portStr)
          xs ->
            pure $
              fromMaybe
                (head xs)
                (listToMaybe [i | i <- xs, Sock.addrFamily i == Sock.AF_INET])
      sock <- Sock.socket (Sock.addrFamily ai) Sock.Stream (Sock.addrProtocol ai)
      Cexc.onException
        ( do
            Sock.setSocketOption sock Sock.ReuseAddr 1
            Sock.bind sock (Sock.addrAddress ai)
            Sock.listen sock 128
            actualPort <- fromIntegral <$> Sock.socketPort sock
            pure (sock, actualPort)
        )
        (closeSocketQuiet sock)

    closeFixtureSocket :: (Sock.Socket, Int) -> IO ()
    closeFixtureSocket (sock, _) = closeSocketQuiet sock

    closeSocketQuiet :: Sock.Socket -> IO ()
    closeSocketQuiet s =
      void (Cexc.try (Sock.close s) :: IO (Either Cexc.SomeException ()))

fixtureApp :: Application
fixtureApp req respond = do
  revVar <- newTVarIO (1 :: Int)
  fixtureAppWithRev revVar req respond

fixtureAppWithRev :: TVar Int -> Application
fixtureAppWithRev revVar req respond =
  case pathInfo req of
    ["healthz"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          (encode (object ["ok" .= True, "service" .= ("collector-fixture" :: Text)]))
    ["chat"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 chatSpaHtml))
    ["api", "conversations"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          ( encode
              [ object
                  [ "id" .= expectedFixtureConversationId
                  , "title" .= ("CDP Interrogation Qualification" :: Text)
                  , "update_time" .= (1766745600 :: Int)
                  ]
              ]
          )
    ["api", "conversation", "conv-wd01-001"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          ( encode $
              object
                [ "conversation_id" .= expectedFixtureConversationId
                , "title" .= ("CDP Interrogation Qualification" :: Text)
                , "messages"
                    .= [ object
                           [ "seq" .= (0 :: Int)
                           , "role" .= ("user" :: Text)
                           , "text" .= ("First user message without immediate reply." :: Text)
                           ]
                       , object
                           [ "seq" .= (1 :: Int)
                           , "role" .= ("user" :: Text)
                           , "text" .= ("Follow-up clarification before assistant responds." :: Text)
                           ]
                       , object
                           [ "seq" .= (2 :: Int)
                           , "role" .= ("assistant" :: Text)
                           , "text" .= ("Unified non-alternating sequence confirmed via CDP." :: Text)
                           ]
                       ]
                ]
          )
    ["auth-wall"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 authWallHtml))
    ["aimode", "history"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 aiModeHistoryHtml))
    ["search"] -> do
      rev <- atomically (readTVar revVar)
      let isThreadB = lookup "mstk" (queryString req) == Just (Just "wd03-thread-b")
          pageHtml =
            if isThreadB
              then aiModeThreadBHtml
              else aiModeThreadAHtml rev
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 pageHtml))
    ["async", "folif"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 aiModeFolifWireHtml))
    ["openai", "app"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 openAiAppHtml))
    ["c", convUuid] ->
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 (openAiThreadPageHtml convUuid)))
    ["backend-api", "conversations"] -> do
      rev <- atomically (readTVar revVar)
      respond $
        responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          (openAiConversationsListJson rev)
    ["backend-api", "conversation", convUuid] -> do
      rev <- atomically (readTVar revVar)
      let bodyJson =
            if convUuid == expectedOaiThread2Uuid
              then openAiThread2V2Json
              else openAiThread1V1Json rev
      respond $
        responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          bodyJson
    ["claude", "app"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 claudeAppHtml))
    ["chat", convUuid] ->
      respond $
        responseLBS
          status200
          [(hContentType, "text/html; charset=utf-8")]
          (BL.fromStrict (TE.encodeUtf8 (claudeThreadPageHtml convUuid)))
    ["api", "organizations"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          (encode [object ["uuid" .= expectedClaudeOrgUuid, "name" .= ("FUDD Org" :: Text)]])
    ["api", "organizations", _orgId, "chat_conversations"] -> do
      rev <- atomically (readTVar revVar)
      respond $
        responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          (claudeConversationsListJson rev)
    ["api", "organizations", _orgId, "chat_conversations", convUuid] -> do
      rev <- atomically (readTVar revVar)
      let bodyJson =
            if convUuid == expectedClaudeThread2Uuid
              then claudeThread2Json
              else claudeThread1Json rev
      respond $
        responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          bodyJson
    _ ->
      respond $
        responseLBS
          status404
          [(hContentType, "text/plain; charset=utf-8")]
          "not found"

chatSpaHtml :: Text
chatSpaHtml =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head><meta charset='utf-8'><title>FUDD Collector SPA Fixture</title></head>"
    , "<body>"
    , "  <main id='chat-root' data-hydrated='false'><p>Loading thread...</p></main>"
    , "  <script>"
    , "    (async () => {"
    , "      const listRes = await fetch('/api/conversations');"
    , "      const listData = await listRes.json();"
    , "      const convId = listData[0].id;"
    , "      const convRes = await fetch('/api/conversation/' + convId);"
    , "      const conv = await convRes.json();"
    , "      const root = document.getElementById('chat-root');"
    , "      root.innerHTML = '';"
    , "      const h1 = document.createElement('h1');"
    , "      h1.textContent = conv.title;"
    , "      root.appendChild(h1);"
    , "      for (const m of conv.messages) {"
    , "        const art = document.createElement('article');"
    , "        art.setAttribute('data-role', m.role);"
    , "        art.setAttribute('data-seq', String(m.seq));"
    , "        art.textContent = '[' + m.role + '] ' + m.text;"
    , "        root.appendChild(art);"
    , "      }"
    , "      root.setAttribute('data-hydrated', 'true');"
    , "    })();"
    , "  </script>"
    , "</body>"
    , "</html>"
    ]

authWallHtml :: Text
authWallHtml =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head><meta charset='utf-8'><title>Just a moment...</title></head>"
    , "<body><div id='challenge-running'>Verify you are human</div></body>"
    , "</html>"
    ]

aiModeHistoryHtml :: Text
aiModeHistoryHtml =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head><meta charset='utf-8'><title>Google AI Mode History Fixture</title></head>"
    , "<body>"
    , "  <nav role='navigation'>"
    , "    <a href='/search?udm=50&q=haskell+collector&mstk=wd03-thread-a'>Haskell Collector Architecture</a>"
    , "    <a href='/search?udm=50&q=s3+vault&mstk=wd03-thread-b'>S3 Raw Vault Deduplication</a>"
    , "  </nav>"
    , "  <main id='rcnt'><p>Select a thread from history.</p></main>"
    , "</body>"
    , "</html>"
    ]

aiModeThreadAHtml :: Int -> Text
aiModeThreadAHtml rev =
  T.unlines
    ( [ "<!DOCTYPE html>"
      , "<html>"
      , "<head><meta charset='utf-8'><title>Haskell Collector Architecture - Google Search</title></head>"
      , "<body>"
      , "  <main id='rcnt'>"
      , "    <div data-scope-id='turn' jsuid='aim_t1'>"
      , "      <div jsname='y5v2y'>How does the Collector store conversations?</div>"
      , "      <div class='Zkbeff' data-subtree='aimc'>"
      , "        <div data-container-id='main-col'>"
      , "          <p>Collector persists an <strong>ordered sequence</strong> of typed message blocks.</p>"
      , "          <table><tr><th>Layer</th><th>Store</th></tr><tr><td>Raw</td><td>S3</td></tr><tr><td>Structured</td><td>PostgreSQL</td></tr></table>"
      , "          <pre><code class='language-haskell'>upsertConversation pool acctUid mbRaw conv</code></pre>"
      , "        </div>"
      , "        <div data-container-id='rhs-col'>"
      , "          <div data-crb-el='kXllB'><a href='https://whatsupfudd.com/' aria-label='FUDD Platform'>FUDD</a></div>"
      , "        </div>"
      , "      </div>"
      , "    </div>"
      ]
        <> ( if rev >= 2
              then
                [ "    <div data-scope-id='turn' jsuid='aim_t2'>"
                , "      <div jsname='y5v2y'>How are incremental updates handled?</div>"
                , "      <div class='Zkbeff' data-subtree='aimc'>"
                , "        <div data-container-id='main-col'>"
                , "          <p>Unchanged prefix messages keep their exact UUIDs while new turns append cleanly.</p>"
                , "        </div>"
                , "      </div>"
                , "    </div>"
                ]
              else []
           )
        <> [ "  </main>"
           , "  <script>fetch('/async/folif?udm=50&mstk=wd03-thread-a').catch(() => {});</script>"
           , "</body>"
           , "</html>"
           ]
    )

aiModeThreadBHtml :: Text
aiModeThreadBHtml =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head><meta charset='utf-8'><title>S3 Raw Vault Deduplication - Google Search</title></head>"
    , "<body>"
    , "  <main id='rcnt'>"
    , "    <div data-scope-id='turn' jsuid='aim_b1'>"
    , "      <div jsname='y5v2y'>How does S3 deduplication work?</div>"
    , "      <div class='Zkbeff' data-subtree='aimc'>"
    , "        <div data-container-id='main-col'>"
    , "          <p>Raw payloads are hashed with <code>SHA-256</code> before upload.</p>"
    , "        </div>"
    , "      </div>"
    , "    </div>"
    , "  </main>"
    , "</body>"
    , "</html>"
    ]

aiModeFolifWireHtml :: Text
aiModeFolifWireHtml =
  ")]}'\n<div data-scope-id='turn' jsuid='aim_t1'><div class='Zkbeff' data-subtree='aimc'><div data-container-id='main-col'><p>Collector persists an <strong>ordered sequence</strong> of typed message blocks.</p></div></div></div>"

openAiAppHtml :: Text
openAiAppHtml =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head><meta charset='utf-8'><title>ChatGPT Fixture</title></head>"
    , "<body>"
    , "  <main id='oai-root'><p>Loading ChatGPT sidebar...</p></main>"
    , "  <script>"
    , "    (async () => {"
    , "      const res = await fetch('/backend-api/conversations?offset=0&limit=50&order=updated');"
    , "      const data = await res.json();"
    , "      document.getElementById('oai-root').textContent = 'Loaded ' + (data.items ? data.items.length : 0) + ' conversations';"
    , "    })();"
    , "  </script>"
    , "</body>"
    , "</html>"
    ]

openAiThreadPageHtml :: Text -> Text
openAiThreadPageHtml convUuid =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head><meta charset='utf-8'><title>ChatGPT Thread Fixture</title></head>"
    , "<body>"
    , "  <main id='oai-thread'><p>Loading conversation...</p></main>"
    , "  <script>"
    , "    (async () => {"
    , "      const res = await fetch('/backend-api/conversation/" <> convUuid <> "');"
    , "      const data = await res.json();"
    , "      document.getElementById('oai-thread').textContent = data.title || 'Loaded';"
    , "    })();"
    , "  </script>"
    , "</body>"
    , "</html>"
    ]

openAiConversationsListJson :: Int -> BL.ByteString
openAiConversationsListJson rev =
  let t1Update :: Double
      t1Update = if rev >= 2 then 1766700900.0 else 1766700500.0
   in encode $
        object
          [ "items"
              .= [ object
                     [ "id" .= expectedOaiThread1Uuid
                     , "title" .= ("OpenAI V1 Branched Analysis" :: Text)
                     , "create_time" .= (1766700000.0 :: Double)
                     , "update_time" .= t1Update
                     ]
                 , object
                     [ "id" .= expectedOaiThread2Uuid
                     , "title" .= ("OpenAI V2 Code Review" :: Text)
                     , "create_time" .= (1766700100.0 :: Double)
                     , "update_time" .= (1766700200.0 :: Double)
                     ]
                 ]
          , "total" .= (2 :: Int)
          , "limit" .= (50 :: Int)
          , "offset" .= (0 :: Int)
          ]

openAiThread1V1Json :: Int -> BL.ByteString
openAiThread1V1Json rev =
  let activeLeaf :: Text
      activeLeaf = if rev >= 2 then "a1-regenerated" else "a1-final"
      updTime :: Double
      updTime = if rev >= 2 then 1766700900.0 else 1766700500.0
   in encode $
        object
          [ "conversation_id" .= expectedOaiThread1Uuid
          , "title" .= ("OpenAI V1 Branched Analysis" :: Text)
          , "create_time" .= (1766700000.0 :: Double)
          , "update_time" .= updTime
          , "current_node" .= activeLeaf
          , "default_model_slug" .= ("gpt-5" :: Text)
          , "mapping"
              .= object
                [ "root"
                    .= object
                      [ "id" .= ("root" :: Text)
                      , "parent" .= (Nothing :: Maybe Text)
                      , "children" .= (["u1"] :: [Text])
                      ]
                , "u1"
                    .= object
                      [ "id" .= ("u1" :: Text)
                      , "parent" .= ("root" :: Text)
                      , "children" .= (["a1-think", "a1-regenerated"] :: [Text])
                      , "message"
                          .= object
                            [ "id" .= ("u1" :: Text)
                            , "author" .= object ["role" .= ("user" :: Text)]
                            , "create_time" .= (1766700010.0 :: Double)
                            , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= (["Compute quarterly metrics"] :: [Text])]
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
                                             [ "summary" .= ("Planning calculation" :: Text)
                                             , "content" .= ("Running aggregation script." :: Text)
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
                            , "content" .= object ["content_type" .= ("execution_output" :: Text), "text" .= ("Q4=128.4" :: Text)]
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
                                             , "asset_pointer" .= ("file-service://chart-q4" :: Text)
                                             ]
                                         ]
                                  ]
                            ]
                      ]
                , "a1-regenerated"
                    .= object
                      [ "id" .= ("a1-regenerated" :: Text)
                      , "parent" .= ("u1" :: Text)
                      , "children" .= ([] :: [Text])
                      , "message"
                          .= object
                            [ "id" .= ("a1-regenerated" :: Text)
                            , "author" .= object ["role" .= ("assistant" :: Text)]
                            , "create_time" .= (1766700890.0 :: Double)
                            , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= (["Regenerated Q4 summary: 128.4."] :: [Text])]
                            ]
                      ]
                ]
          ]

openAiThread2V2Json :: BL.ByteString
openAiThread2V2Json =
  encode $
    object
      [ "conversation_id" .= expectedOaiThread2Uuid
      , "title" .= ("OpenAI V2 Code Review" :: Text)
      , "create_time" .= (1766700100.0 :: Double)
      , "update_time" .= (1766700200.0 :: Double)
      , "current_node" .= ("v2-m2" :: Text)
      , "page_info" .= object ["has_previous_page" .= False, "has_next_page" .= False]
      , "messages"
          .= [ object
                 [ "id" .= ("v2-m1" :: Text)
                 , "author" .= object ["role" .= ("user" :: Text)]
                 , "create_time" .= (1766700110.0 :: Double)
                 , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= (["Review Hasql pool config"] :: [Text])]
                 , "metadata" .= object []
                 ]
             , object
                 [ "id" .= ("v2-m2" :: Text)
                 , "author" .= object ["role" .= ("assistant" :: Text)]
                 , "create_time" .= (1766700190.0 :: Double)
                 , "content" .= object ["content_type" .= ("text" :: Text), "parts" .= (["Use Pc.idlenessTimeout for idle connections."] :: [Text])]
                 , "metadata" .= object ["parent_id" .= ("v2-m1" :: Text)]
                 ]
             ]
      ]

claudeAppHtml :: Text
claudeAppHtml =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head><meta charset='utf-8'><title>Claude Fixture</title></head>"
    , "<body>"
    , "  <main id='claude-root'><p>Loading Claude organizations...</p></main>"
    , "  <script>"
    , "    (async () => {"
    , "      const orgRes = await fetch('/api/organizations');"
    , "      const orgs = await orgRes.json();"
    , "      const orgId = orgs[0].uuid;"
    , "      const listRes = await fetch('/api/organizations/' + orgId + '/chat_conversations');"
    , "      const items = await listRes.json();"
    , "      document.getElementById('claude-root').textContent = 'Loaded ' + items.length + ' Claude threads';"
    , "    })();"
    , "  </script>"
    , "</body>"
    , "</html>"
    ]

claudeThreadPageHtml :: Text -> Text
claudeThreadPageHtml convUuid =
  T.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head><meta charset='utf-8'><title>Claude Thread Fixture</title></head>"
    , "<body>"
    , "  <main id='claude-thread'><p>Loading Claude thread...</p></main>"
    , "  <script>"
    , "    (async () => {"
    , "      const res = await fetch('/api/organizations/" <> expectedClaudeOrgUuid <> "/chat_conversations/" <> convUuid <> "?tree=True&rendering_mode=messages&render_all_tools=true');"
    , "      const data = await res.json();"
    , "      document.getElementById('claude-thread').textContent = data.name || 'Loaded';"
    , "    })();"
    , "  </script>"
    , "</body>"
    , "</html>"
    ]

claudeConversationsListJson :: Int -> BL.ByteString
claudeConversationsListJson rev =
  let t1Updated :: Text
      t1Updated = if rev >= 2 then "2026-12-27T10:15:00Z" else "2026-12-27T10:05:00Z"
   in encode
        [ object
            [ "uuid" .= expectedClaudeThread1Uuid
            , "name" .= ("Claude Artifact & Branching Test" :: Text)
            , "created_at" .= ("2026-12-27T10:00:00Z" :: Text)
            , "updated_at" .= t1Updated
            ]
        , object
            [ "uuid" .= expectedClaudeThread2Uuid
            , "name" .= ("Claude Unchanged Thread" :: Text)
            , "created_at" .= ("2026-12-27T09:00:00Z" :: Text)
            , "updated_at" .= ("2026-12-27T09:02:00Z" :: Text)
            ]
        ]

claudeThread1Json :: Int -> BL.ByteString
claudeThread1Json rev =
  let activeLeaf :: Text
      activeLeaf = if rev >= 2 then "cl-m2-retry" else "cl-m2-orig"
      updAt :: Text
      updAt = if rev >= 2 then "2026-12-27T10:15:00Z" else "2026-12-27T10:05:00Z"
   in encode $
        object
          [ "uuid" .= expectedClaudeThread1Uuid
          , "name" .= ("Claude Artifact & Branching Test" :: Text)
          , "created_at" .= ("2026-12-27T10:00:00Z" :: Text)
          , "updated_at" .= updAt
          , "current_leaf_message_uuid" .= activeLeaf
          , "chat_messages"
              .= [ object
                     [ "uuid" .= ("cl-m1" :: Text)
                     , "parent_message_uuid" .= ("00000000-0000-4000-8000-000000000000" :: Text)
                     , "sender" .= ("human" :: Text)
                     , "text" .= ("Generate a PostgreSQL view artifact for collector." :: Text)
                     , "created_at" .= ("2026-12-27T10:00:05Z" :: Text)
                     , "updated_at" .= ("2026-12-27T10:00:05Z" :: Text)
                     , "attachments"
                         .= [ object
                                [ "file_name" .= ("schema_notes.txt" :: Text)
                                , "file_type" .= ("text/plain" :: Text)
                                , "file_size" .= (42 :: Int)
                                , "extracted_content" .= ("Use chat.v_conversation_overview" :: Text)
                                ]
                            ]
                     ]
                 , object
                     [ "uuid" .= ("cl-m2-orig" :: Text)
                     , "parent_message_uuid" .= ("cl-m1" :: Text)
                     , "sender" .= ("assistant" :: Text)
                     , "text" .= ("" :: Text)
                     , "created_at" .= ("2026-12-27T10:01:00Z" :: Text)
                     , "updated_at" .= ("2026-12-27T10:01:00Z" :: Text)
                     , "content"
                         .= [ object
                                [ "type" .= ("thinking" :: Text)
                                , "summary" .= ("Designing overview SQL" :: Text)
                                , "thinking" .= ("Joining chat.conversation with chat.account." :: Text)
                                ]
                            , object
                                [ "type" .= ("tool_use" :: Text)
                                , "id" .= ("tu-art-1" :: Text)
                                , "name" .= ("artifacts" :: Text)
                                , "input"
                                    .= object
                                      [ "id" .= ("overview-sql" :: Text)
                                      , "title" .= ("Overview View SQL" :: Text)
                                      , "language" .= ("sql" :: Text)
                                      , "type" .= ("application/vnd.ant.code" :: Text)
                                      , "content" .= ("CREATE VIEW chat.v_overview AS SELECT * FROM chat.conversation;" :: Text)
                                      ]
                                ]
                            , object
                                [ "type" .= ("text" :: Text)
                                , "text" .= ("Created the overview SQL artifact." :: Text)
                                ]
                            ]
                     ]
                 , object
                     [ "uuid" .= ("cl-m2-retry" :: Text)
                     , "parent_message_uuid" .= ("cl-m1" :: Text)
                     , "sender" .= ("assistant" :: Text)
                     , "text" .= ("Regenerated concise SQL view response." :: Text)
                     , "created_at" .= ("2026-12-27T10:14:55Z" :: Text)
                     , "updated_at" .= ("2026-12-27T10:14:55Z" :: Text)
                     ]
                 ]
          ]

claudeThread2Json :: BL.ByteString
claudeThread2Json =
  encode $
    object
      [ "uuid" .= expectedClaudeThread2Uuid
      , "name" .= ("Claude Unchanged Thread" :: Text)
      , "created_at" .= ("2026-12-27T09:00:00Z" :: Text)
      , "updated_at" .= ("2026-12-27T09:02:00Z" :: Text)
      , "current_leaf_message_uuid" .= ("cl2-m2" :: Text)
      , "chat_messages"
          .= [ object
                 [ "uuid" .= ("cl2-m1" :: Text)
                 , "parent_message_uuid" .= ("00000000-0000-4000-8000-000000000000" :: Text)
                 , "sender" .= ("human" :: Text)
                 , "text" .= ("Quick check" :: Text)
                 , "created_at" .= ("2026-12-27T09:00:10Z" :: Text)
                 ]
             , object
                 [ "uuid" .= ("cl2-m2" :: Text)
                 , "parent_message_uuid" .= ("cl2-m1" :: Text)
                 , "sender" .= ("assistant" :: Text)
                 , "text" .= ("All systems nominal." :: Text)
                 , "created_at" .= ("2026-12-27T09:01:50Z" :: Text)
                 ]
             ]
      ]
