{-# LANGUAGE ScopedTypeVariables #-}

module Wd02a
  ( tests
  ) where

import Collector.Core.Config
  ( BrowserConfig (..)
  , DaemonConfig (..)
  , defaultBrowserConf
  , defaultDaemonConf
  , withTargetEndpoint
  )
import Collector.Core.Types
  ( AccountTarget (..)
  , InterrogationBundle (..)
  , InterrogationReport (..)
  , VendorId (..)
  )
import Collector.Infra.Browser.CdpClient
  ( BrowserVersionInfo (..)
  , CdpTargetInfo (..)
  , getBrowserVersion
  , openTargetTab
  )
import Collector.Infra.Browser.Endpoint
  ( FixturePlan (..)
  , formatUrlHost
  , isIpLiteral
  , isLoopbackHost
  , parseEndpointLocator
  , planFixtureEndpoint
  , rewriteWsDebuggerUrl
  )
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Orchestration.DaemonLoop
  ( CycleSummary (..)
  , TargetOutcome (..)
  , newDaemonHandle
  , runDaemonLoop
  )
import Collector.Test.FixtureServer
  ( FixtureEndpoint (..)
  , withFixtureServerPlan
  )
import Collector.Vendors.Probe.Driver (driverForVendor)
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, writeTVar)
import qualified Control.Exception as Cexc
import Control.Monad (forever, void)
import Data.Aeson (Object, Value (..), decode, encode, object, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client (defaultManagerSettings, httpLbs, newManager, parseRequest, responseBody, responseStatus)
import Network.HTTP.Types (hContentType, status200, status404, statusCode)
import qualified Network.Socket as Sock
import Network.Wai (Application, pathInfo, responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import qualified Network.WebSockets as WS
import qualified Options as Opt
import qualified Options.Cli as Cli
import qualified Options.ConfFile as Fo
import qualified Options.Runtime as Rt
import Test.Hspec

data NamedMockBrowser = NamedMockBrowser
  { nmbBanner :: Text
  , nmbHttpPort :: Int
  , nmbOpenTabs :: TVar (Map Text Text)
  }

withNamedMockBrowser :: Text -> (NamedMockBrowser -> IO a) -> IO a
withNamedMockBrowser banner action =
  Cexc.bracket openLocalSocket Sock.close $ \wsSock -> do
    wsPort <- fromIntegral <$> Sock.socketPort wsSock
    tabsVar <- newTVarIO (Map.singleton "anchor-0" "about:blank")
    nextVar <- newTVarIO (1 :: Int)
    withAsync (acceptWs banner wsSock) $ \_ ->
      Warp.testWithApplication (pure (namedHttpApp banner wsPort nextVar tabsVar)) $ \httpPort ->
        action
          NamedMockBrowser
            { nmbBanner = banner
            , nmbHttpPort = httpPort
            , nmbOpenTabs = tabsVar
            }
  where
    openLocalSocket :: IO Sock.Socket
    openLocalSocket = do
      s <- Sock.socket Sock.AF_INET Sock.Stream Sock.defaultProtocol
      Sock.setSocketOption s Sock.ReuseAddr 1
      Sock.bind s (Sock.SockAddrInet 0 (Sock.tupleToHostAddress (127, 0, 0, 1)))
      Sock.listen s 16
      pure s

    namedHttpApp :: Text -> Int -> TVar Int -> TVar (Map Text Text) -> Application
    namedHttpApp bnr wsPort nextVar tabsVar req respond =
      case pathInfo req of
        ["json", "version"] ->
          respond $
            responseLBS
              status200
              [(hContentType, "application/json")]
              ( encode $
                  object
                    [ "Browser" .= bnr
                    , "Protocol-Version" .= ("1.3" :: Text)
                    , "webSocketDebuggerUrl"
                        .= ("ws://127.0.0.1:" <> T.pack (show wsPort) <> "/devtools/browser")
                    ]
              )
        ["json", "list"] -> do
          tabs <- atomically (readTVar tabsVar)
          let items =
                [ object
                    [ "id" .= tid
                    , "type" .= ("page" :: Text)
                    , "title" .= bnr
                    , "url" .= u
                    , "webSocketDebuggerUrl"
                        .= ("ws://127.0.0.1:" <> T.pack (show wsPort) <> "/devtools/page/" <> tid)
                    ]
                | (tid, u) <- Map.toAscList tabs
                ]
          respond $ responseLBS status200 [(hContentType, "application/json")] (encode items)
        ["json", "new"] -> do
          tid <- atomically $ do
            n <- readTVar nextVar
            writeTVar nextVar (n + 1)
            let t = "tab-" <> T.pack (show n)
            modifyTVar' tabsVar (Map.insert t "about:blank")
            pure t
          respond $
            responseLBS
              status200
              [(hContentType, "application/json")]
              ( encode $
                  object
                    [ "id" .= tid
                    , "type" .= ("page" :: Text)
                    , "title" .= bnr
                    , "url" .= ("about:blank" :: Text)
                    , "webSocketDebuggerUrl"
                        .= ("ws://127.0.0.1:" <> T.pack (show wsPort) <> "/devtools/page/" <> tid)
                    ]
              )
        ["json", "close", tid] -> do
          atomically $ modifyTVar' tabsVar (Map.delete tid)
          respond $ responseLBS status200 [(hContentType, "text/plain")] "closing"
        _ ->
          respond $ responseLBS status404 [(hContentType, "text/plain")] "not found"

    acceptWs :: Text -> Sock.Socket -> IO ()
    acceptWs bnr listenSock =
      forever $ do
        (connSock, _) <- Sock.accept listenSock
        void . forkIO $
          Cexc.finally
            ( do
                pending <- WS.makePendingConnection connSock WS.defaultConnectionOptions
                conn <- WS.acceptRequest pending
                serveWs bnr conn
            )
            (Sock.close connSock)

    serveWs :: Text -> WS.Connection -> IO ()
    serveWs bnr conn = do
      lock <- newMVar ()
      urlVar <- newTVarIO ("about:blank" :: Text)
      let sendV v = withMVar lock $ \_ -> WS.sendTextData conn (encode v)
          loop = do
            raw <- WS.receiveData conn
            case decode raw :: Maybe Object of
              Nothing -> loop
              Just obj -> do
                let mbId = parseMaybe (.: "id") obj :: Maybe Int
                    mbMethod = parseMaybe (.: "method") obj :: Maybe Text
                    params = fromMaybe mempty (parseMaybe (.: "params") obj :: Maybe Object)
                case (mbId, mbMethod) of
                  (Just rid, Just "Page.navigate") -> do
                    let navUrl = fromMaybe "about:blank" (parseMaybe (.: "url") params)
                    atomically $ writeTVar urlVar navUrl
                    sendV $ object ["id" .= rid, "result" .= object ["frameId" .= ("f1" :: Text)]]
                    sendV $ object ["method" .= ("Page.loadEventFired" :: Text), "params" .= object ["timestamp" .= (1.0 :: Double)]]
                  (Just rid, Just "Runtime.evaluate") -> do
                    cur <- atomically (readTVar urlVar)
                    let payload =
                          TE.decodeUtf8 . BL.toStrict . encode $
                            object
                              [ "finalUrl" .= cur
                              , "title" .= bnr
                              , "authChallenge" .= Null
                              , "domHtml" .= ("<main>" <> bnr <> "</main>")
                              , "domText" .= ("Served by " <> bnr)
                              ]
                    sendV $
                      object
                        [ "id" .= rid
                        , "result" .= object ["result" .= object ["type" .= ("string" :: Text), "value" .= payload]]
                        ]
                  (Just rid, Just _) ->
                    sendV $ object ["id" .= rid, "result" .= object []]
                  _ -> pure ()
                loop
      Cexc.catch loop (\(_ :: Cexc.SomeException) -> pure ())

tests :: Spec
tests = describe "COL-WD02-A: Split Host_A / Host_B Execution & Routable Fixture Server" $ do
  describe "Endpoint classification, locator parsing & WS URL rewriting" $ do
    it "classifies loopback and IP literals accurately across IPv4 and IPv6" $ do
      isLoopbackHost "127.0.0.1" `shouldBe` True
      isLoopbackHost "127.0.1.1" `shouldBe` True
      isLoopbackHost "localhost" `shouldBe` True
      isLoopbackHost "[::1]" `shouldBe` True
      isLoopbackHost "192.168.1.50" `shouldBe` False
      isLoopbackHost "chromium-host.lan" `shouldBe` False

      isIpLiteral "192.168.1.50" `shouldBe` True
      isIpLiteral "999.1.1.1" `shouldBe` False
      isIpLiteral "[fe80::1]" `shouldBe` True
      isIpLiteral "chromium-host.lan" `shouldBe` False
      formatUrlHost "fe80::1" `shouldBe` "[fe80::1]"
      formatUrlHost "192.168.1.50" `shouldBe` "192.168.1.50"

    it "parses host:port profile locators for single-host and multi-host targets" $ do
      parseEndpointLocator "9222" `shouldBe` Just (Nothing, 9222)
      parseEndpointLocator ":9223" `shouldBe` Just (Nothing, 9223)
      parseEndpointLocator "192.168.1.50:9222" `shouldBe` Just (Just "192.168.1.50", 9222)
      parseEndpointLocator "host-b.internal:19222" `shouldBe` Just (Just "host-b.internal", 19222)
      parseEndpointLocator "[::1]:9222" `shouldBe` Just (Just "::1", 9222)
      parseEndpointLocator "bad:99999" `shouldBe` Nothing

    it "rewrites Host_B loopback webSocketDebuggerUrl to remote Host_B endpoint while preserving local mock ports" $ do
      let localCfg = (defaultBrowserConf "/tmp/col") {cdpHostBC = "127.0.0.1", cdpPortBC = 9222}
      rewriteWsDebuggerUrl localCfg "127.0.0.1" "ws://127.0.0.1:45123/devtools/page/t1"
        `shouldBe` "ws://127.0.0.1:45123/devtools/page/t1"

      let remoteCfg = (defaultBrowserConf "/tmp/col") {cdpHostBC = "192.168.10.42", cdpPortBC = 9222}
      rewriteWsDebuggerUrl remoteCfg "192.168.10.42" "ws://127.0.0.1:9223/devtools/page/t1"
        `shouldBe` "ws://192.168.10.42:9222/devtools/page/t1"

      let tunnelCfg =
            (defaultBrowserConf "/tmp/col")
              { cdpHostBC = "127.0.0.1"
              , cdpPortBC = 19222
              , rewriteWsEndpointBC = Just True
              }
      rewriteWsDebuggerUrl tunnelCfg "127.0.0.1" "ws://127.0.0.1:9222/devtools/page/t9"
        `shouldBe` "ws://127.0.0.1:19222/devtools/page/t9"

    it "rewrites live CdpClient /json/version and /json/new URLs when rewriteWsEndpoint is enabled" $ do
      let proxiedApp :: Application
          proxiedApp req respond =
            case pathInfo req of
              ["json", "version"] ->
                respond $
                  responseLBS
                    status200
                    [(hContentType, "application/json")]
                    ( encode $
                        object
                          [ "Browser" .= ("RemoteHostB/134.0" :: Text)
                          , "Protocol-Version" .= ("1.3" :: Text)
                          , "webSocketDebuggerUrl" .= ("ws://127.0.0.1:9222/devtools/browser/abc" :: Text)
                          ]
                    )
              ["json", "new"] ->
                respond $
                  responseLBS
                    status200
                    [(hContentType, "application/json")]
                    ( encode $
                        object
                          [ "id" .= ("remote-tab-1" :: Text)
                          , "type" .= ("page" :: Text)
                          , "webSocketDebuggerUrl" .= ("ws://127.0.0.1:9222/devtools/page/remote-tab-1" :: Text)
                          ]
                    )
              _ -> respond $ responseLBS status404 [] "not found"

      Warp.testWithApplication (pure proxiedApp) $ \proxyPort -> do
        let cfg =
              (defaultBrowserConf "/tmp/col")
                { cdpHostBC = "127.0.0.1"
                , cdpPortBC = proxyPort
                , rewriteWsEndpointBC = Just True
                }
        eiVer <- getBrowserVersion cfg
        let expectedBrowserWs = "ws://127.0.0.1:" <> T.pack (show proxyPort) <> "/devtools/browser/abc"
            expectedTabWs = "ws://127.0.0.1:" <> T.pack (show proxyPort) <> "/devtools/page/remote-tab-1"
        fmap (.wsDebuggerUrlBV) eiVer `shouldBe` Right (Just expectedBrowserWs)
        eiTab <- openTargetTab cfg "about:blank"
        fmap (.wsUrlTI) eiTab `shouldBe` Right (Just expectedTabWs)

  describe "FixtureServer multi-interface binding & Host_A/Host_B planning" $ do
    it "plans 0.0.0.0 bind automatically when an explicit non-loopback fixtureHost is configured" $ do
      let cfg =
            (defaultBrowserConf "/tmp/col")
              { cdpHostBC = "127.0.0.1"
              , fixtureHostBC = Just "192.168.1.10"
              , fixturePortBC = Just 18885
              }
      eiPlan <- planFixtureEndpoint cfg
      eiPlan
        `shouldBe` Right
          FixturePlan
            { fpBindHost = "0.0.0.0"
            , fpAdvertisedHost = "192.168.1.10"
            , fpRequestedPort = 18885
            }

    it "binds FixtureServer on 0.0.0.0, serves /healthz and /chat, and formats remote callback URL" $ do
      let plan =
            FixturePlan
              { fpBindHost = "0.0.0.0"
              , fpAdvertisedHost = "127.0.0.1"
              , fpRequestedPort = 0
              }
      withFixtureServerPlan plan $ \fe -> do
        fe.feBindHost `shouldBe` "0.0.0.0"
        fe.fePort `shouldSatisfy` (> 0)
        mgr <- newManager defaultManagerSettings
        healthReq <- parseRequest (T.unpack (fe.feBaseUrl <> "/healthz"))
        healthResp <- httpLbs healthReq mgr
        statusCode (responseStatus healthResp) `shouldBe` 200
        T.unpack (TE.decodeUtf8 (BL.toStrict (responseBody healthResp))) `shouldContain` "\"ok\":true"

        chatReq <- parseRequest (T.unpack (fe.feBaseUrl <> "/chat"))
        chatResp <- httpLbs chatReq mgr
        statusCode (responseStatus chatResp) `shouldBe` 200
        T.unpack (TE.decodeUtf8 (BL.toStrict (responseBody chatResp))) `shouldContain` "chat-root"

    it "skips local Chromium auto-launch on Host_A when cdpHost points to an unreachable remote Host_B" $ do
      let badRemoteCfg =
            (defaultBrowserConf "/tmp/col-no-spawn")
              { cdpHostBC = "192.0.2.1"
              , cdpPortBC = 9
              , binaryBC = "/nonexistent/chromium-must-not-be-invoked"
              , autoLaunchBC = True
              , commandTimeoutMsBC = 250
              }
      marker <- withManagedBrowser badRemoteCfg (pure ("skipped-local-spawn" :: Text))
      marker `shouldBe` "skipped-local-spawn"

    it "routes targets with distinct Host_B endpoints in a single daemon cycle and merges YAML Host_A/Host_B options" $ do
      let cli = Cli.CliOptions {Cli.debug = Nothing, Cli.configFile = Nothing, Cli.job = Nothing}
          env = Cli.EnvOptions {Cli.appHome = Just "/tmp/fudd-wd02a"}
          fileOpts =
            Fo.defaultFileOptions
              { Fo.browser =
                  Just
                    Fo.defaultBrowserOpts
                      { Fo.cdpHost = Just "10.20.30.40"
                      , Fo.cdpPort = Just 9222
                      , Fo.rewriteWsEndpoint = Just True
                      , Fo.fixtureBindHost = Just "0.0.0.0"
                      , Fo.fixtureHost = Just "10.20.30.1"
                      , Fo.fixturePort = Just 18889
                      }
              }
      rt <- Opt.mergeOptions cli fileOpts env
      rt.browserConf.cdpHostBC `shouldBe` "10.20.30.40"
      rt.browserConf.rewriteWsEndpointBC `shouldBe` Just True
      rt.browserConf.fixtureHostBC `shouldBe` Just "10.20.30.1"
      rt.browserConf.fixturePortBC `shouldBe` Just 18889

      withNamedMockBrowser "HostB-Instance-1" $ \b1 ->
        withNamedMockBrowser "HostB-Instance-2" $ \b2 -> do
          let baseCfg =
                (defaultBrowserConf "/tmp/col-multi")
                  { cdpHostBC = "127.0.0.1"
                  , cdpPortBC = b1.nmbHttpPort
                  , navigationWaitMsBC = 50
                  }
              t1 =
                AccountTarget
                  { targetId = "t-host-b1"
                  , targetLabel = "Account on Host B1"
                  , targetVendor = GoogleAiMode
                  , targetUrl = "https://vendor1.example/chat"
                  , targetCdpHost = Just "127.0.0.1"
                  , targetCdpPort = Just b1.nmbHttpPort
                  , targetWirePattern = Nothing
                  , targetDomSelector = "main"
                  }
              t2 =
                AccountTarget
                  { targetId = "t-host-b2"
                  , targetLabel = "Account on Host B2"
                  , targetVendor = OpenAiChatGpt
                  , targetUrl = "https://vendor2.example/chat"
                  , targetCdpHost = Just "localhost"
                  , targetCdpPort = Just b2.nmbHttpPort
                  , targetWirePattern = Nothing
                  , targetDomSelector = "main"
                  }
              eff2 = withTargetEndpoint baseCfg t2
          eff2.cdpHostBC `shouldBe` "localhost"
          eff2.cdpPortBC `shouldBe` b2.nmbHttpPort

          handle <- newDaemonHandle
          let dCfg = defaultDaemonConf {pollIntervalSecDC = 0, jitterSecDC = 0, threadPacingMsDC = 5, maxCyclesDC = Just 1}
          summaries <- runDaemonLoop handle baseCfg dCfg driverForVendor [t1, t2]
          case summaries of
            [cs] ->
              case cs.cycleOutcomesCS of
                [TargetSuccess bun1, TargetSuccess bun2] -> do
                  bun1.bundleReport.reportPageTitle `shouldBe` "HostB-Instance-1"
                  bun2.bundleReport.reportPageTitle `shouldBe` "HostB-Instance-2"
                other -> expectationFailure ("Unexpected multi-host outcomes: " <> show other)
            other -> expectationFailure ("Unexpected summaries: " <> show other)
