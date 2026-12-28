{-# LANGUAGE ScopedTypeVariables #-}

module Wd01
  ( tests
  ) where

import Collector.Core.Config
  ( BrowserConfig (..)
  , DaemonConfig (..)
  , defaultBrowserConf
  , defaultDaemonConf
  )
import Collector.Core.Types
  ( AccountTarget (..)
  , AuthStatus (..)
  , CdpError (..)
  , InterrogationBundle (..)
  , InterrogationReport (..)
  , SyncError (..)
  , VendorId (..)
  , parseVendorId
  , vendorSlug
  )
import Collector.Infra.Browser.CdpClient
  ( BrowserVersionInfo (..)
  , CdpTargetInfo (..)
  , evalJsText
  , getBrowserVersion
  , listTargets
  , sendCdp
  , withCdpSession
  )
import Collector.Infra.Browser.TabSession (withEphemeralTab)
import Collector.Orchestration.DaemonLoop
  ( CycleSummary (..)
  , DaemonHandle (..)
  , TargetOutcome (..)
  , computeCycleDelayMs
  , newDaemonHandle
  , requestShutdown
  , runDaemonLoop
  , sleepInterruptibleMs
  )
import Collector.Vendors.Probe.Driver (driverForVendor)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (mapConcurrently, withAsync)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM
  ( TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , readTVar
  , writeTVar
  )
import qualified Control.Exception as Cexc
import Control.Monad (forM_, forever, void)
import Data.Aeson (Object, Value (..), decode, encode, object, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types (hContentType, status200, status404)
import qualified Network.Socket as Sock
import Network.Wai (Application, pathInfo, rawQueryString, responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import qualified Network.WebSockets as WS
import qualified Options as Opt
import qualified Options.Cli as Cli
import qualified Options.ConfFile as Fo
import qualified Options.Runtime as Rt
import qualified S3.Types as S3t
import qualified System.Posix.Env as Senv
import Test.Hspec

data MockCdpState = MockCdpState
  { mcsWsPort :: Int
  , mcsNextTabNum :: TVar Int
  , mcsOpenTabs :: TVar (Map Text Text)
  , mcsCloseCount :: TVar Int
  }

withMockCdpBrowser :: (BrowserConfig -> MockCdpState -> IO a) -> IO a
withMockCdpBrowser action =
  Cexc.bracket openEphemeralListenSocket Sock.close $ \wsListenSock -> do
    wsPort <- fromIntegral <$> Sock.socketPort wsListenSock
    nextTabVar <- newTVarIO (1 :: Int)
    tabsVar <- newTVarIO (Map.singleton "anchor-0" "about:blank")
    closeCntVar <- newTVarIO (0 :: Int)
    let st =
          MockCdpState
            { mcsWsPort = wsPort
            , mcsNextTabNum = nextTabVar
            , mcsOpenTabs = tabsVar
            , mcsCloseCount = closeCntVar
            }
    withAsync (acceptMockWsLoop wsListenSock) $ \_ ->
      Warp.testWithApplication (pure (mockCdpHttpApp st)) $ \httpPort -> do
        let cfg =
              (defaultBrowserConf "/tmp/col-wd01-test")
                { cdpHostBC = "127.0.0.1"
                , cdpPortBC = httpPort
                , commandTimeoutMsBC = 1500
                , navigationWaitMsBC = 250
                }
        action cfg st

openEphemeralListenSocket :: IO Sock.Socket
openEphemeralListenSocket = do
  sock <- Sock.socket Sock.AF_INET Sock.Stream Sock.defaultProtocol
  Sock.setSocketOption sock Sock.ReuseAddr 1
  Sock.bind sock (Sock.SockAddrInet 0 (Sock.tupleToHostAddress (127, 0, 0, 1)))
  Sock.listen sock 32
  pure sock

acceptMockWsLoop :: Sock.Socket -> IO ()
acceptMockWsLoop listenSock =
  forever $ do
    (connSock, _) <- Sock.accept listenSock
    void . forkIO $
      Cexc.finally
        ( do
            pending <- WS.makePendingConnection connSock WS.defaultConnectionOptions
            conn <- WS.acceptRequest pending
            serveMockCdpWs conn
        )
        (Sock.close connSock)

mockCdpHttpApp :: MockCdpState -> Application
mockCdpHttpApp st req respond =
  case pathInfo req of
    ["json", "version"] ->
      respond $
        responseLBS
          status200
          [(hContentType, "application/json")]
          ( encode $
              object
                [ "Browser" .= ("MockChromium/134.0.0.0" :: Text)
                , "Protocol-Version" .= ("1.3" :: Text)
                , "User-Agent" .= ("MockChromium" :: Text)
                , "webSocketDebuggerUrl"
                    .= ("ws://127.0.0.1:" <> T.pack (show st.mcsWsPort) <> "/devtools/browser" :: Text)
                ]
          )
    ["json", "list"] -> do
      tabs <- atomically (readTVar st.mcsOpenTabs)
      let payload =
            [ object
                [ "id" .= tid
                , "type" .= ("page" :: Text)
                , "title" .= ("Mock Tab " <> tid)
                , "url" .= turl
                , "webSocketDebuggerUrl"
                    .= ("ws://127.0.0.1:" <> T.pack (show st.mcsWsPort) <> "/devtools/page/" <> tid)
                ]
            | (tid, turl) <- Map.toAscList tabs
            ]
      respond $ responseLBS status200 [(hContentType, "application/json")] (encode payload)
    ["json", "new"] -> do
      let q = T.dropWhile (== '?') (TE.decodeUtf8 (rawQueryString req))
          initUrl = if T.null q then "about:blank" else q
      tid <- atomically $ do
        n <- readTVar st.mcsNextTabNum
        writeTVar st.mcsNextTabNum (n + 1)
        let newId = "tab-" <> T.pack (show n)
        modifyTVar' st.mcsOpenTabs (Map.insert newId initUrl)
        pure newId
      respond $
        responseLBS
          status200
          [(hContentType, "application/json")]
          ( encode $
              object
                [ "id" .= tid
                , "type" .= ("page" :: Text)
                , "title" .= ("New Tab" :: Text)
                , "url" .= initUrl
                , "webSocketDebuggerUrl"
                    .= ("ws://127.0.0.1:" <> T.pack (show st.mcsWsPort) <> "/devtools/page/" <> tid)
                ]
          )
    ["json", "close", tid] -> do
      atomically $ do
        modifyTVar' st.mcsOpenTabs (Map.delete tid)
        modifyTVar' st.mcsCloseCount (+ 1)
      respond $ responseLBS status200 [(hContentType, "text/plain")] "Target is closing"
    _ ->
      respond $ responseLBS status404 [(hContentType, "text/plain")] "Not found"

serveMockCdpWs :: WS.Connection -> IO ()
serveMockCdpWs conn = do
  sendLock <- newMVar ()
  currentUrlVar <- newTVarIO ("about:blank" :: Text)
  let sendJson :: Value -> IO ()
      sendJson v = withMVar sendLock $ \_ -> WS.sendTextData conn (encode v)

      loop = do
        raw <- WS.receiveData conn
        case decode raw :: Maybe Object of
          Nothing -> loop
          Just obj -> do
            let mbId = parseMaybe (.: "id") obj :: Maybe Int
                mbMethod = parseMaybe (.: "method") obj :: Maybe Text
                mbParams = parseMaybe (.: "params") obj :: Maybe Object
            case (mbId, mbMethod) of
              (Just rpcId, Just methodName) ->
                handleRpc sendJson currentUrlVar conn rpcId methodName (fromMaybe mempty mbParams)
              _ -> pure ()
            loop
  Cexc.catch loop (\(_ :: Cexc.SomeException) -> pure ())

handleRpc :: (Value -> IO ()) -> TVar Text -> WS.Connection -> Int -> Text -> Object -> IO ()
handleRpc sendJson currentUrlVar conn rpcId methodName params =
  case methodName of
    "Test.echoDelayed" -> do
      let delayMs = fromMaybe 10 (parseMaybe (.: "delayMs") params)
          tag = fromMaybe "" (parseMaybe (.: "tag") params :: Maybe Text)
      void . forkIO $ do
        threadDelay (delayMs * 1000)
        sendJson $ object ["id" .= rpcId, "result" .= object ["tag" .= tag]]
    "Test.hang" ->
      pure ()
    "Test.dropSocket" ->
      WS.sendClose conn ("simulated crash" :: Text)
    "Page.navigate" -> do
      let navUrl = fromMaybe "about:blank" (parseMaybe (.: "url") params)
      atomically $ writeTVar currentUrlVar navUrl
      sendJson $ object ["id" .= rpcId, "result" .= object ["frameId" .= ("frame-1" :: Text)]]
      void . forkIO $ do
        threadDelay 15000
        sendJson $
          object
            [ "method" .= ("Network.requestWillBeSent" :: Text)
            , "params" .= object ["requestId" .= ("req-list" :: Text)]
            ]
        sendJson $
          object
            [ "method" .= ("Network.responseReceived" :: Text)
            , "params"
                .= object
                  [ "requestId" .= ("req-list" :: Text)
                  , "response"
                      .= object
                        [ "url" .= (navUrl <> "/api/conversations")
                        , "status" .= (200 :: Int)
                        , "mimeType" .= ("application/json" :: Text)
                        ]
                  ]
            ]
        sendJson $
          object
            [ "method" .= ("Network.loadingFinished" :: Text)
            , "params" .= object ["requestId" .= ("req-list" :: Text)]
            ]
        sendJson $
          object
            [ "method" .= ("Page.loadEventFired" :: Text)
            , "params" .= object ["timestamp" .= (1.0 :: Double)]
            ]
    "Network.getResponseBody" -> do
      let reqId = fromMaybe "" (parseMaybe (.: "requestId") params :: Maybe Text)
      sendJson $
        object
          [ "id" .= rpcId
          , "result"
              .= object
                [ "body" .= ("{\"requestId\":\"" <> reqId <> "\",\"items\":[1,2,3]}")
                , "base64Encoded" .= False
                ]
          ]
    "Runtime.evaluate" -> do
      let expr = fromMaybe "" (parseMaybe (.: "expression") params :: Maybe Text)
      curUrl <- atomically (readTVar currentUrlVar)
      if "THROW_TEST_ERR" `T.isInfixOf` expr
        then
          sendJson $
            object
              [ "id" .= rpcId
              , "result"
                  .= object
                    [ "exceptionDetails" .= object ["text" .= ("Uncaught ReferenceError" :: Text)]
                    ]
              ]
        else do
          let isAuthWall = "auth-wall" `T.isInfixOf` curUrl
              probePayload =
                encode $
                  object
                    [ "finalUrl" .= curUrl
                    , "title" .= (if isAuthWall then "Just a moment..." else "Mock Vendor Chat" :: Text)
                    , "authChallenge"
                        .= (if isAuthWall then Just ("cloudflare_turnstile_challenge" :: Text) else Nothing)
                    , "domHtml" .= ("<main id='chat-root'><article>Hello from mock DOM</article></main>" :: Text)
                    , "domText" .= ("Hello from mock DOM" :: Text)
                    ]
              strVal = TE.decodeUtf8 (BL.toStrict probePayload)
          sendJson $
            object
              [ "id" .= rpcId
              , "result" .= object ["result" .= object ["type" .= ("string" :: Text), "value" .= strVal]]
              ]
    _ ->
      sendJson $ object ["id" .= rpcId, "result" .= object []]

requireWsUrl :: BrowserConfig -> IO Text
requireWsUrl cfg = do
  eiVer <- getBrowserVersion cfg
  case eiVer of
    Left err -> fail ("getBrowserVersion failed: " <> show err)
    Right ver ->
      case ver.wsDebuggerUrlBV of
        Nothing -> fail "Missing wsDebuggerUrlBV"
        Just u -> pure u

tests :: Spec
tests = describe "COL-WD01: FUDD Config, STM CDP Engine & Daemon Loop" $ do
  describe "Options & YAML configuration merging" $ do
    it "expands $ENV/subpath and bare $ENV accurately in resolveEnvValue" $ do
      Senv.setEnv "COL_WD01_HOME" "/opt/fudd/col" True
      r1 <- Opt.resolveEnvValue "$COL_WD01_HOME/profiles/dev"
      r1 `shouldBe` Just "/opt/fudd/col/profiles/dev"
      r2 <- Opt.resolveEnvValue "$COL_WD01_HOME"
      r2 `shouldBe` Just "/opt/fudd/col"
      r3 <- Opt.resolveEnvValue "/var/lib/collector"
      r3 `shouldBe` Just "/var/lib/collector"
      r4 <- Opt.resolveEnvValue "$COL_WD01_UNSET_VAR_XYZ/path"
      r4 `shouldBe` Nothing

    it "merges S3, Browser, and Daemon YAML options into RunOptions" $ do
      Senv.setEnv "COL_WD01_PROF" "/tmp/fudd-prof" True
      let cli = Cli.CliOptions {Cli.debug = Just 2, Cli.configFile = Nothing, Cli.job = Nothing}
          env = Cli.EnvOptions {Cli.appHome = Just "/tmp/fudd-home"}
          s3Opts =
            Fo.S3Options
              { Fo.accessKey = Just "ak-dev"
              , Fo.secretKey = Just "sk-dev"
              , Fo.host = Just "http://127.0.0.1:9000"
              , Fo.region = Just "eu-west-1"
              , Fo.bucket = Just "chats-raw"
              }
          brOpts =
            Fo.BrowserOpts
              { Fo.cdpHost = Just "127.0.0.1"
              , Fo.cdpPort = Just 9333
              , Fo.binary = Just "google-chrome"
              , Fo.profileDir = Just "$COL_WD01_PROF/acct1"
              , Fo.autoLaunch = Just True
              , Fo.headless = Just False
              , Fo.commandTimeoutMs = Just 12000
              , Fo.navigationWaitMs = Just 1800
              , Fo.maxNetworkBufferMb = Just 32
              , Fo.rewriteWsEndpoint = Nothing
              , Fo.fixtureBindHost = Nothing
              , Fo.fixtureHost = Nothing
              , Fo.fixturePort = Nothing
              }
          dmOpts =
            Fo.DaemonOpts
              { Fo.pollIntervalSec = Just 120
              , Fo.jitterSec = Just 10
              , Fo.threadPacingMs = Just 500
              , Fo.maxCycles = Just 4
              , Fo.targets =
                  Just
                    [ Fo.ProbeTargetOpts
                        { Fo.id = Just "t1"
                        , Fo.label = Just "OpenAI Dev"
                        , Fo.vendor = Just "openai-chatgpt"
                        , Fo.url = "https://chatgpt.com"
                        , Fo.cdpHost = Nothing
                        , Fo.cdpPort = Nothing
                        , Fo.wirePattern = Just "/backend-api/"
                        , Fo.domSelector = Just "main"
                        }
                    ]
              }
          fileOpts =
            Fo.FileOptions
              { Fo.debug = Just 1
              , Fo.primaryLocale = Nothing
              , Fo.db = Nothing
              , Fo.server = Nothing
              , Fo.jwt = Nothing
              , Fo.cors = Nothing
              , Fo.s3store = Just s3Opts
              , Fo.browser = Just brOpts
              , Fo.daemon = Just dmOpts
              , Fo.ops = Nothing
              }
      rt <- Opt.mergeOptions cli fileOpts env
      rt.debug `shouldBe` 2
      fmap S3t.bucket rt.s3store `shouldBe` Just "chats-raw"
      rt.browserConf.cdpPortBC `shouldBe` 9333
      rt.browserConf.profileDirBC `shouldBe` "/tmp/fudd-prof/acct1"
      rt.daemonConf.pollIntervalSecDC `shouldBe` 120
      length rt.daemonConf.targetsDC `shouldBe` 1

    it "parses canonical vendor identifiers resiliently" $ do
      parseVendorId "google-aimode" `shouldBe` Just GoogleAiMode
      parseVendorId "chatgpt" `shouldBe` Just OpenAiChatGpt
      parseVendorId "Anthropic_Claude" `shouldBe` Just AnthropicClaude
      vendorSlug GoogleAiMode `shouldBe` "google-aimode"

  describe "STM CDP Client & Ephemeral Tab Lifecycle" $ do
    it "correlates out-of-order concurrent RPC replies without deadlock" $
      withMockCdpBrowser $ \cfg _ -> do
        wsUrl <- requireWsUrl cfg
        eiRes <-
          withCdpSession wsUrl $ \sess ->
            mapConcurrently
              ( \i -> do
                  let tag = "msg-" <> T.pack (show i)
                      delayMs = ((17 - i) * 4) `mod` 45 + 5
                  sendCdp
                    sess
                    1500
                    "Test.echoDelayed"
                    (object ["tag" .= tag, "delayMs" .= delayMs])
              )
              [1 :: Int .. 16]
        case eiRes of
          Left err -> expectationFailure (show err)
          Right replies -> do
            let extracted =
                  [ case r of
                      Right (Object o) -> parseMaybe (.: "tag") o
                      _ -> Nothing
                  | r <- replies
                  ]
            extracted `shouldBe` [Just ("msg-" <> T.pack (show i)) | i <- [1 :: Int .. 16]]

    it "times out hung CDP commands and fails fast on unexpected socket disconnect" $
      withMockCdpBrowser $ \cfg _ -> do
        wsUrl <- requireWsUrl cfg
        eiTimeout <-
          withCdpSession wsUrl $ \sess ->
            sendCdp sess 120 "Test.hang" (object [])
        eiTimeout `shouldBe` Right (Left (CdpCommandTimeout "Test.hang" 120))

        eiDrop <-
          withCdpSession wsUrl $ \sess ->
            sendCdp sess 1000 "Test.dropSocket" (object [])
        case eiDrop of
          Right (Left (CdpDisconnected _)) -> pure ()
          Left (CdpDisconnected _) -> pure ()
          other -> expectationFailure ("Expected CdpDisconnected, got: " <> show other)

    it "surfaces JavaScript runtime exceptions from Runtime.evaluate" $
      withMockCdpBrowser $ \cfg _ -> do
        wsUrl <- requireWsUrl cfg
        eiJs <-
          withCdpSession wsUrl $ \sess ->
            evalJsText sess 1000 "THROW_TEST_ERR()"
        case eiJs of
          Right (Left (CdpJsException msg)) -> T.unpack msg `shouldContain` "ReferenceError"
          other -> expectationFailure ("Expected CdpJsException, got: " <> show other)

    it "closes ephemeral tabs cleanly on both success and exception paths" $
      withMockCdpBrowser $ \cfg st -> do
        eiInit <- listTargets cfg
        baselineCount <-
          case eiInit of
            Left err -> fail (show err)
            Right ts -> pure (length ts)

        eiOk <-
          withEphemeralTab cfg $ \tgt _ ->
            pure (Right tgt.targetIdTI)
        case eiOk of
          Left err -> expectationFailure (show err)
          Right tid -> T.unpack tid `shouldContain` "tab-"

        (withEphemeralTab cfg (\_ _ -> Cexc.throwIO (userError "simulated failure")) :: IO (Either CdpError ()))
          `shouldThrow` anyIOException

        eiAfter <- listTargets cfg
        case eiAfter of
          Left err -> expectationFailure (show err)
          Right afterTargets -> length afterTargets `shouldBe` baselineCount

        closedTotal <- atomically (readTVar st.mcsCloseCount)
        closedTotal `shouldBe` 2

  describe "Daemon Loop, Network Body Tap & Interruptible Sleep" $ do
    it "executes multi-cycle interrogation, captures wire bodies, detects auth walls, and wakes immediately on shutdown" $
      withMockCdpBrowser $ \cfg st -> do
        let okTarget =
              AccountTarget
                { targetId = "acct-aimode"
                , targetLabel = "AI Mode Dev"
                , targetVendor = GoogleAiMode
                , targetUrl = "https://mock.vendor.local/chat"
                , targetCdpHost = Nothing
                , targetCdpPort = Nothing
                , targetWirePattern = Just "/api/"
                , targetDomSelector = "#chat-root"
                }
            wallTarget =
              AccountTarget
                { targetId = "acct-claude"
                , targetLabel = "Claude Auth Wall"
                , targetVendor = AnthropicClaude
                , targetUrl = "https://mock.vendor.local/auth-wall"
                , targetCdpHost = Nothing
                , targetCdpPort = Nothing
                , targetWirePattern = Just "/api/"
                , targetDomSelector = "body"
                }
            dCfg =
              defaultDaemonConf
                { pollIntervalSecDC = 0
                , jitterSecDC = 0
                , threadPacingMsDC = 10
                , maxCyclesDC = Just 3
                }

        handle <- newDaemonHandle
        summaries <- runDaemonLoop handle cfg dCfg driverForVendor [okTarget, wallTarget]
        length summaries `shouldBe` 3

        forM_ summaries $ \cs ->
          case cs.cycleOutcomesCS of
            [TargetSuccess bundle, TargetFailure _ (SyncAuthRequired AnthropicClaude reason)] -> do
              bundle.bundleReport.reportAuth `shouldBe` AuthOk
              bundle.bundleReport.reportWireFrameCount `shouldBe` 1
              T.unpack bundle.bundleDomText `shouldContain` "Hello from mock DOM"
              T.unpack reason `shouldContain` "cloudflare"
            other -> expectationFailure ("Unexpected outcomes: " <> show other)

        eiRem <- listTargets cfg
        case eiRem of
          Left err -> expectationFailure (show err)
          Right remainingTargets -> length remainingTargets `shouldBe` 1

        closedTotal <- atomically (readTVar st.mcsCloseCount)
        closedTotal `shouldBe` 6

        h2 <- newDaemonHandle
        _ <- forkIO $ do
          threadDelay 30000
          requestShutdown h2
        interrupted <- sleepInterruptibleMs h2.shutdownVarDH 10000
        interrupted `shouldBe` True

        let d1 = computeCycleDelayMs 300 15 1
        d1 `shouldSatisfy` (\ms -> ms >= 285000 && ms <= 315000)
