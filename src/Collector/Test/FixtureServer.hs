{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Test.FixtureServer
  ( FixtureEndpoint (..)
  , withFixtureServerPlan
  , withFixtureServer
  , fixtureApp
  , expectedFixtureConversationId
  ) where

import Collector.Infra.Browser.Endpoint (FixturePlan (..), formatUrlHost)
import Control.Concurrent.Async (withAsync)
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
import Network.Wai (Application, pathInfo, responseLBS)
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

withFixtureServer :: (Int -> IO a) -> IO a
withFixtureServer action =
  withFixtureServerPlan (FixturePlan "127.0.0.1" "127.0.0.1" 0) $ \fe ->
    action fe.fePort

withFixtureServerPlan :: FixturePlan -> (FixtureEndpoint -> IO a) -> IO a
withFixtureServerPlan plan action =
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
    withAsync (Warp.runSettingsSocket Warp.defaultSettings sock fixtureApp) $ \_ ->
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
fixtureApp req respond =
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
