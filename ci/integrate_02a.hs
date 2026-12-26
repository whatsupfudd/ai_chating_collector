#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd02a directory. No Git, DB or network operations.
module Main where

import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , makeAbsolute
  )
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))

edits :: [(FilePath, [(T.Text, T.Text)])]
edits =
  [ ( "package.yaml"
    , [ ( "version:             0.1.0.1"
      , "version:             0.1.2.1"
      )
      , ( "- ci/integrate_01.hs\n- examples/config.yaml"
      , "- ci/integrate_01.hs\n- ci/integrate_02a.hs\n- examples/config.yaml"
      )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.0.1 - 2026-12-26"
      , "## Unreleased\n\n## 0.1.2.1 - 2026-12-26\n- COL-WD02-A: Split Host_A/Host_B execution for collector and Chromium (routable multi-interface FixtureServer, outbound callback IP discovery, preflight /healthz diagnostics, DNS-rebinding IP resolution, remote webSocketDebuggerUrl rewriting, and --cdp-host / --fixture-* CLI & YAML options).\n\n## 0.1.0.1 - 2026-12-26"
      )
      ]
    )
  , ( "README.md"
    , [ ( "**Development increment: COL-WD01 — Chromium CDP interrogation engine and developer daemon (0.1.0.1).**"
      , "**Development increment: COL-WD02-A — Split Host_A / Host_B collector & Chromium execution (0.1.2.1).**"
      )
      , ( "See [docs/COL-WD01.md](docs/COL-WD01.md) for architecture and validation details."
      , "See [docs/COL-WD01.md](docs/COL-WD01.md) and [docs/COL-WD02A.md](docs/COL-WD02A.md) for architecture, split Host_A/Host_B qualification (`--cdp-host`, `--fixture-host`, `--fixture-port`), and validation details."
      )
      ]
    )
  , ( "src/Collector/Core/Types.hs"
    , [ ( "  , targetUrl :: Text\n  , targetCdpPort :: Maybe Int"
      , "  , targetUrl :: Text\n  , targetCdpHost :: Maybe Text\n  , targetCdpPort :: Maybe Int"
      )
      ]
    )
  , ( "src/Collector/Core/Config.hs"
    , [ ( "  , toAccountTarget\n  , withTargetPort\n  ) where"
      , "  , toAccountTarget\n  , withTargetEndpoint\n  , withTargetPort\n  ) where"
      )
      , ( "  , ptcUrl :: Text\n  , ptcCdpPort :: Maybe Int"
      , "  , ptcUrl :: Text\n  , ptcCdpHost :: Maybe Text\n  , ptcCdpPort :: Maybe Int"
      )
      , ( "  , navigationWaitMsBC :: Int\n  , maxNetworkBufferMbBC :: Int\n  }"
      , "  , navigationWaitMsBC :: Int\n  , maxNetworkBufferMbBC :: Int\n  , rewriteWsEndpointBC :: Maybe Bool\n  , fixtureBindHostBC :: Maybe Text\n  , fixtureHostBC :: Maybe Text\n  , fixturePortBC :: Maybe Int\n  }"
      )
      , ( "    , navigationWaitMsBC = 2500\n    , maxNetworkBufferMbBC = 64\n    }"
      , "    , navigationWaitMsBC = 2500\n    , maxNetworkBufferMbBC = 64\n    , rewriteWsEndpointBC = Nothing\n    , fixtureBindHostBC = Nothing\n    , fixtureHostBC = Nothing\n    , fixturePortBC = Nothing\n    }"
      )
      , ( "    , targetUrl = ptc.ptcUrl\n    , targetCdpPort = ptc.ptcCdpPort"
      , "    , targetUrl = ptc.ptcUrl\n    , targetCdpHost = ptc.ptcCdpHost\n    , targetCdpPort = ptc.ptcCdpPort"
      )
      , ( "withTargetPort :: BrowserConfig -> AccountTarget -> BrowserConfig\nwithTargetPort bc tgt =\n  case tgt.targetCdpPort of\n    Nothing -> bc\n    Just p -> bc {cdpPortBC = p}"
      , "withTargetEndpoint :: BrowserConfig -> AccountTarget -> BrowserConfig\nwithTargetEndpoint bc tgt =\n  let bcHost =\n        case tgt.targetCdpHost of\n          Nothing -> bc\n          Just h -> bc {cdpHostBC = h}\n   in case tgt.targetCdpPort of\n        Nothing -> bcHost\n        Just p -> bcHost {cdpPortBC = p}\n\nwithTargetPort :: BrowserConfig -> AccountTarget -> BrowserConfig\nwithTargetPort = withTargetEndpoint"
      )
      ]
    )
  , ( "src/Collector/Infra/Browser/CdpClient.hs"
    , [ ( "import Collector.Core.Config (BrowserConfig (..))\nimport Collector.Core.Types (CdpError (..))"
      , "import Collector.Core.Config (BrowserConfig (..))\nimport Collector.Core.Types (CdpError (..))\nimport Collector.Infra.Browser.Endpoint\n  ( formatUrlHost\n  , resolveCdpDialHost\n  , rewriteWsDebuggerUrl\n  , stripIpv6Brackets\n  )"
      )
      , ( "cdpBaseHttpUrl :: BrowserConfig -> String\ncdpBaseHttpUrl cfg =\n  \"http://\" <> T.unpack cfg.cdpHostBC <> \":\" <> show cfg.cdpPortBC\n\ngetBrowserVersion :: BrowserConfig -> IO (Either CdpError BrowserVersionInfo)\ngetBrowserVersion cfg = do\n  mgr <- mkCdpHttpManager (min 5000 cfg.commandTimeoutMsBC)\n  let url = cdpBaseHttpUrl cfg <> \"/json/version\"\n  eiResp <- Cexc.try $ do\n    req <- parseRequest url\n    httpLbs req mgr\n  case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of\n    Left ex ->\n      pure . Left . CdpHttpError $\n        \"Cannot reach Chromium CDP at \"\n          <> T.pack url\n          <> \" (\"\n          <> T.pack (show ex)\n          <> \"). Launch Chromium with --remote-debugging-port=\"\n          <> T.pack (show cfg.cdpPortBC)\n          <> \" or enable autoLaunch.\"\n    Right resp ->\n      let code = statusCode (responseStatus resp)\n       in if code < 200 || code >= 300\n            then pure . Left . CdpHttpError $ \"HTTP \" <> T.pack (show code) <> \" from \" <> T.pack url\n            else case eitherDecode (responseBody resp) of\n              Left err -> pure . Left . CdpUnexpectedPayload $ T.pack err\n              Right info -> pure $ Right info\n\nlistTargets :: BrowserConfig -> IO (Either CdpError [CdpTargetInfo])\nlistTargets cfg = do\n  mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC\n  let url = cdpBaseHttpUrl cfg <> \"/json/list\"\n  eiResp <- Cexc.try $ do\n    req <- parseRequest url\n    httpLbs req mgr\n  case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of\n    Left ex -> pure . Left . CdpHttpError $ T.pack (show ex)\n    Right resp ->\n      case eitherDecode (responseBody resp) of\n        Left err -> pure . Left . CdpUnexpectedPayload $ T.pack err\n        Right targets -> pure $ Right targets\n\nopenTargetTab :: BrowserConfig -> Text -> IO (Either CdpError CdpTargetInfo)\nopenTargetTab cfg initialUrl = do\n  mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC\n  let url = cdpBaseHttpUrl cfg <> \"/json/new?\" <> T.unpack initialUrl\n  eiPut <- Cexc.try $ do\n    baseReq <- parseRequest url\n    let putReq = baseReq {method = \"PUT\"}\n    resp <- httpLbs putReq mgr\n    if statusCode (responseStatus resp) == 405\n      then httpLbs baseReq mgr\n      else pure resp\n  case (eiPut :: Either Cexc.SomeException (Response BL.ByteString)) of\n    Left ex -> pure . Left . CdpHttpError $ \"Failed to open new CDP tab: \" <> T.pack (show ex)\n    Right resp ->\n      let code = statusCode (responseStatus resp)\n       in if code < 200 || code >= 300\n            then pure . Left . CdpHttpError $ \"HTTP \" <> T.pack (show code) <> \" opening CDP tab\"\n            else case eitherDecode (responseBody resp) of\n              Left err -> pure . Left . CdpUnexpectedPayload $ \"Invalid /json/new payload: \" <> T.pack err\n              Right target -> pure $ Right target\n\ncloseTargetTab :: BrowserConfig -> Text -> IO (Either CdpError ())\ncloseTargetTab cfg targetId = do\n  mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC\n  let url = cdpBaseHttpUrl cfg <> \"/json/close/\" <> T.unpack targetId\n  eiResp <- Cexc.try $ do\n    req <- parseRequest url\n    httpLbs req mgr\n  case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of\n    Left ex -> pure . Left . CdpHttpError $ \"Failed closing CDP tab \" <> targetId <> \": \" <> T.pack (show ex)\n    Right resp ->\n      let code = statusCode (responseStatus resp)\n       in if code >= 200 && code < 300 || code == 404\n            then pure $ Right ()\n            else pure . Left . CdpHttpError $ \"HTTP \" <> T.pack (show code) <> \" closing tab \" <> targetId"
      , "cdpDialBaseUrl :: BrowserConfig -> IO (Either CdpError (Text, String))\ncdpDialBaseUrl cfg = do\n  eiDialHost <- resolveCdpDialHost cfg.cdpHostBC cfg.cdpPortBC\n  pure $\n    fmap\n      (\\dialHost -> (dialHost, \"http://\" <> T.unpack (formatUrlHost dialHost) <> \":\" <> show cfg.cdpPortBC))\n      eiDialHost\n\nnormalizeVersionInfo :: BrowserConfig -> Text -> BrowserVersionInfo -> BrowserVersionInfo\nnormalizeVersionInfo cfg dialHost info =\n  info {wsDebuggerUrlBV = fmap (rewriteWsDebuggerUrl cfg dialHost) info.wsDebuggerUrlBV}\n\nnormalizeTargetInfo :: BrowserConfig -> Text -> CdpTargetInfo -> CdpTargetInfo\nnormalizeTargetInfo cfg dialHost tgt =\n  tgt {wsUrlTI = fmap (rewriteWsDebuggerUrl cfg dialHost) tgt.wsUrlTI}\n\ngetBrowserVersion :: BrowserConfig -> IO (Either CdpError BrowserVersionInfo)\ngetBrowserVersion cfg = do\n  eiBase <- cdpDialBaseUrl cfg\n  case eiBase of\n    Left err -> pure $ Left err\n    Right (dialHost, baseUrl) -> do\n      mgr <- mkCdpHttpManager (min 5000 cfg.commandTimeoutMsBC)\n      let url = baseUrl <> \"/json/version\"\n      eiResp <- Cexc.try $ do\n        req <- parseRequest url\n        httpLbs req mgr\n      case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of\n        Left ex ->\n          pure . Left . CdpHttpError $\n            \"Cannot reach Chromium CDP at \"\n              <> cfg.cdpHostBC\n              <> \":\"\n              <> T.pack (show cfg.cdpPortBC)\n              <> \" (\"\n              <> T.pack (show ex)\n              <> \"). Launch Chromium with --remote-debugging-port=\"\n              <> T.pack (show cfg.cdpPortBC)\n              <> \" or enable autoLaunch.\"\n        Right resp ->\n          let code = statusCode (responseStatus resp)\n           in if code < 200 || code >= 300\n                then pure . Left . CdpHttpError $ \"HTTP \" <> T.pack (show code) <> \" from \" <> T.pack url\n                else case eitherDecode (responseBody resp) of\n                  Left err -> pure . Left . CdpUnexpectedPayload $ T.pack err\n                  Right info -> pure . Right $ normalizeVersionInfo cfg dialHost info\n\nlistTargets :: BrowserConfig -> IO (Either CdpError [CdpTargetInfo])\nlistTargets cfg = do\n  eiBase <- cdpDialBaseUrl cfg\n  case eiBase of\n    Left err -> pure $ Left err\n    Right (dialHost, baseUrl) -> do\n      mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC\n      let url = baseUrl <> \"/json/list\"\n      eiResp <- Cexc.try $ do\n        req <- parseRequest url\n        httpLbs req mgr\n      case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of\n        Left ex -> pure . Left . CdpHttpError $ T.pack (show ex)\n        Right resp ->\n          case eitherDecode (responseBody resp) of\n            Left err -> pure . Left . CdpUnexpectedPayload $ T.pack err\n            Right targets -> pure . Right $ map (normalizeTargetInfo cfg dialHost) targets\n\nopenTargetTab :: BrowserConfig -> Text -> IO (Either CdpError CdpTargetInfo)\nopenTargetTab cfg initialUrl = do\n  eiBase <- cdpDialBaseUrl cfg\n  case eiBase of\n    Left err -> pure $ Left err\n    Right (dialHost, baseUrl) -> do\n      mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC\n      let url = baseUrl <> \"/json/new?\" <> T.unpack initialUrl\n      eiPut <- Cexc.try $ do\n        baseReq <- parseRequest url\n        let putReq = baseReq {method = \"PUT\"}\n        resp <- httpLbs putReq mgr\n        if statusCode (responseStatus resp) == 405\n          then httpLbs baseReq mgr\n          else pure resp\n      case (eiPut :: Either Cexc.SomeException (Response BL.ByteString)) of\n        Left ex -> pure . Left . CdpHttpError $ \"Failed to open new CDP tab: \" <> T.pack (show ex)\n        Right resp ->\n          let code = statusCode (responseStatus resp)\n           in if code < 200 || code >= 300\n                then pure . Left . CdpHttpError $ \"HTTP \" <> T.pack (show code) <> \" opening CDP tab\"\n                else case eitherDecode (responseBody resp) of\n                  Left err -> pure . Left . CdpUnexpectedPayload $ \"Invalid /json/new payload: \" <> T.pack err\n                  Right target -> pure . Right $ normalizeTargetInfo cfg dialHost target\n\ncloseTargetTab :: BrowserConfig -> Text -> IO (Either CdpError ())\ncloseTargetTab cfg targetId = do\n  eiBase <- cdpDialBaseUrl cfg\n  case eiBase of\n    Left err -> pure $ Left err\n    Right (_, baseUrl) -> do\n      mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC\n      let url = baseUrl <> \"/json/close/\" <> T.unpack targetId\n      eiResp <- Cexc.try $ do\n        req <- parseRequest url\n        httpLbs req mgr\n      case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of\n        Left ex -> pure . Left . CdpHttpError $ \"Failed closing CDP tab \" <> targetId <> \": \" <> T.pack (show ex)\n        Right resp ->\n          let code = statusCode (responseStatus resp)\n           in if code >= 200 && code < 300 || code == 404\n                then pure $ Right ()\n                else pure . Left . CdpHttpError $ \"HTTP \" <> T.pack (show code) <> \" closing tab \" <> targetId"
      )
      , ( "          let host = if null (uriRegName auth) then \"127.0.0.1\" else uriRegName auth"
      , "          let cleanReg = T.unpack (stripIpv6Brackets (T.pack (uriRegName auth)))\n              host = if null cleanReg then \"127.0.0.1\" else cleanReg"
      )
      ]
    )
  , ( "src/Collector/Infra/Browser/Launcher.hs"
    , [ ( "import Collector.Core.Config (BrowserConfig (..))\nimport Collector.Infra.Browser.CdpClient (BrowserVersionInfo (..), getBrowserVersion)"
      , "import Collector.Core.Config (BrowserConfig (..))\nimport Collector.Infra.Browser.CdpClient (BrowserVersionInfo (..), getBrowserVersion)\nimport Collector.Infra.Browser.Endpoint (isLoopbackHost)"
      )
      , ( "    Left _\n      | not cfg.autoLaunchBC -> action\n      | otherwise -> do"
      , "    Left _\n      | not cfg.autoLaunchBC -> action\n      | not (isLoopbackHost cfg.cdpHostBC) -> do\n          putStrLn $\n            \"@[Browser] remote CDP host configured (\"\n              <> T.unpack cfg.cdpHostBC\n              <> \":\"\n              <> show cfg.cdpPortBC\n              <> \") is unreachable; skipping local Chromium auto-launch on Host_A.\"\n          action\n      | otherwise -> do"
      )
      ]
    )
  , ( "src/Collector/Vendors/Probe/Driver.hs"
    , [ ( "import Collector.Core.Config (BrowserConfig (..), withTargetPort)"
      , "import Collector.Core.Config (BrowserConfig (..), withTargetEndpoint)"
      )
      , ( "interrogateWithCdp baseCfg tgt = do\n  let cfg = withTargetPort baseCfg tgt"
      , "interrogateWithCdp baseCfg tgt = do\n  let cfg = withTargetEndpoint baseCfg tgt"
      )
      ]
    )
  , ( "src/Collector/Test/FixtureServer.hs"
    , [ ( "module Collector.Test.FixtureServer\n  ( withFixtureServer\n  , fixtureApp\n  , expectedFixtureConversationId\n  ) where\n\nimport Data.Aeson (encode, object, (.=))\nimport qualified Data.ByteString.Lazy as BL\nimport Data.Text (Text)\nimport qualified Data.Text as T\nimport qualified Data.Text.Encoding as TE\nimport Network.HTTP.Types (hContentType, status200, status404)\nimport Network.Wai (Application, pathInfo, responseLBS)\nimport qualified Network.Wai.Handler.Warp as Warp\n\nexpectedFixtureConversationId :: Text\nexpectedFixtureConversationId = \"conv-wd01-001\"\n\nwithFixtureServer :: (Int -> IO a) -> IO a\nwithFixtureServer = Warp.testWithApplication (pure fixtureApp)"
      , "{-# LANGUAGE DerivingStrategies #-}\n{-# LANGUAGE ScopedTypeVariables #-}\n\nmodule Collector.Test.FixtureServer\n  ( FixtureEndpoint (..)\n  , withFixtureServerPlan\n  , withFixtureServer\n  , fixtureApp\n  , expectedFixtureConversationId\n  ) where\n\nimport Collector.Infra.Browser.Endpoint (FixturePlan (..), formatUrlHost)\nimport Control.Concurrent.Async (withAsync)\nimport qualified Control.Exception as Cexc\nimport Control.Monad (void)\nimport Data.Aeson (encode, object, (.=))\nimport qualified Data.ByteString.Lazy as BL\nimport Data.Maybe (fromMaybe, listToMaybe)\nimport Data.Text (Text)\nimport qualified Data.Text as T\nimport qualified Data.Text.Encoding as TE\nimport Network.HTTP.Types (hContentType, status200, status404)\nimport qualified Network.Socket as Sock\nimport Network.Wai (Application, pathInfo, responseLBS)\nimport qualified Network.Wai.Handler.Warp as Warp\n\ndata FixtureEndpoint = FixtureEndpoint\n  { feBindHost :: Text\n  , feAdvertisedHost :: Text\n  , fePort :: Int\n  , feBaseUrl :: Text\n  }\n  deriving stock (Eq, Show)\n\nexpectedFixtureConversationId :: Text\nexpectedFixtureConversationId = \"conv-wd01-001\"\n\nwithFixtureServer :: (Int -> IO a) -> IO a\nwithFixtureServer action =\n  withFixtureServerPlan (FixturePlan \"127.0.0.1\" \"127.0.0.1\" 0) $ \\fe ->\n    action fe.fePort\n\nwithFixtureServerPlan :: FixturePlan -> (FixtureEndpoint -> IO a) -> IO a\nwithFixtureServerPlan plan action =\n  Cexc.bracket openFixtureSocket closeFixtureSocket $ \\(sock, actualPort) -> do\n    let baseUrl =\n          \"http://\"\n            <> formatUrlHost plan.fpAdvertisedHost\n            <> \":\"\n            <> T.pack (show actualPort)\n        endpoint =\n          FixtureEndpoint\n            { feBindHost = plan.fpBindHost\n            , feAdvertisedHost = plan.fpAdvertisedHost\n            , fePort = actualPort\n            , feBaseUrl = baseUrl\n            }\n    withAsync (Warp.runSettingsSocket Warp.defaultSettings sock fixtureApp) $ \\_ ->\n      action endpoint\n  where\n    openFixtureSocket :: IO (Sock.Socket, Int)\n    openFixtureSocket = do\n      let hints =\n            Sock.defaultHints\n              { Sock.addrFlags = [Sock.AI_PASSIVE]\n              , Sock.addrSocketType = Sock.Stream\n              }\n          bindHostStr = T.unpack plan.fpBindHost\n          portStr = show (max 0 plan.fpRequestedPort)\n      infos <- Sock.getAddrInfo (Just hints) (Just bindHostStr) (Just portStr)\n      ai <-\n        case infos of\n          [] -> fail (\"Unable to bind FixtureServer on \" <> bindHostStr <> \":\" <> portStr)\n          xs ->\n            pure $\n              fromMaybe\n                (head xs)\n                (listToMaybe [i | i <- xs, Sock.addrFamily i == Sock.AF_INET])\n      sock <- Sock.socket (Sock.addrFamily ai) Sock.Stream (Sock.addrProtocol ai)\n      Cexc.onException\n        ( do\n            Sock.setSocketOption sock Sock.ReuseAddr 1\n            Sock.bind sock (Sock.addrAddress ai)\n            Sock.listen sock 128\n            actualPort <- fromIntegral <$> Sock.socketPort sock\n            pure (sock, actualPort)\n        )\n        (closeSocketQuiet sock)\n\n    closeFixtureSocket :: (Sock.Socket, Int) -> IO ()\n    closeFixtureSocket (sock, _) = closeSocketQuiet sock\n\n    closeSocketQuiet :: Sock.Socket -> IO ()\n    closeSocketQuiet s =\n      void (Cexc.try (Sock.close s) :: IO (Either Cexc.SomeException ()))"
      )
      , ( "  case pathInfo req of\n    [\"chat\"] ->"
      , "  case pathInfo req of\n    [\"healthz\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"application/json; charset=utf-8\")]\n          (encode (object [\"ok\" .= True, \"service\" .= (\"collector-fixture\" :: Text)]))\n    [\"chat\"] ->"
      )
      ]
    )
  , ( "src/Commands/Daemon.hs"
    , [ ( "      browserCfg =\n        baseBrowser\n          { cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortDCO\n          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchDCO\n          }"
      , "      browserCfg =\n        baseBrowser\n          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostDCO\n          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortDCO\n          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchDCO\n          }"
      )
      ]
    )
  , ( "src/Commands/SyncOnce.hs"
    , [ ( "      browserCfg =\n        baseBrowser\n          { cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortSCO\n          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchSCO\n          }"
      , "      browserCfg =\n        baseBrowser\n          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostSCO\n          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortSCO\n          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchSCO\n          }"
      )
      , ( "                , targetUrl = adHocUrl\n                , targetCdpPort = cliOpts.cdpPortSCO"
      , "                , targetUrl = adHocUrl\n                , targetCdpHost = cliOpts.cdpHostSCO\n                , targetCdpPort = cliOpts.cdpPortSCO"
      )
      ]
    )
  , ( "src/Commands/Qualify.hs"
    , [ ( "import Collector.Infra.Browser.CdpClient (CdpTargetInfo (..), listTargets)\nimport Collector.Infra.Browser.Launcher (withManagedBrowser)\nimport Collector.Infra.Browser.TabSession (ensureAnchorTab)"
      , "import Collector.Infra.Browser.CdpClient (CdpTargetInfo (..), evalJsText, listTargets)\nimport Collector.Infra.Browser.Endpoint (planFixtureEndpoint)\nimport Collector.Infra.Browser.Launcher (withManagedBrowser)\nimport Collector.Infra.Browser.TabSession (ensureAnchorTab, navigateAndSettle, withEphemeralTab)"
      )
      , ( "import Collector.Test.FixtureServer (expectedFixtureConversationId, withFixtureServer)\nimport Collector.Vendors.Probe.Driver (driverForVendor)\nimport Data.List (nub)"
      , "import Collector.Test.FixtureServer\n  ( FixtureEndpoint (..)\n  , expectedFixtureConversationId\n  , withFixtureServerPlan\n  )\nimport Collector.Vendors.Probe.Driver (driverForVendor)\nimport Control.Applicative ((<|>))\nimport Data.List (nub)"
      )
      , ( "      browserCfg =\n        baseBrowser\n          { cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortQCO\n          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchQCO\n          , navigationWaitMsBC = min 1200 baseBrowser.navigationWaitMsBC\n          }\n      cycleCount = max 1 cliOpts.cyclesQCO\n\n  putStrLn $\n    \"@[qualify-cdp] starting COL-WD01 live qualification (cdp=\"\n      <> T.unpack browserCfg.cdpHostBC\n      <> \":\"\n      <> show browserCfg.cdpPortBC\n      <> \", cycles=\"\n      <> show cycleCount\n      <> \")...\"\n\n  withFixtureServer $ \\fixturePort ->\n    withManagedBrowser browserCfg $ do\n      eiAnchor <- ensureAnchorTab browserCfg\n      case eiAnchor of\n        Left err -> failQualify (\"Failed ensuring anchor tab: \" <> renderCdpError err)\n        Right () -> do\n          baselinePages <- countPageTargets browserCfg\n          let chatTarget =\n                AccountTarget\n                  { targetId = \"wd01-spa-fixture\"\n                  , targetLabel = \"COL-WD01 Embedded SPA Chat Fixture\"\n                  , targetVendor = ProbeVendor\n                  , targetUrl = \"http://127.0.0.1:\" <> T.pack (show fixturePort) <> \"/chat\"\n                  , targetCdpPort = Nothing\n                  , targetWirePattern = Just \"/api/\"\n                  , targetDomSelector = \"#chat-root\"\n                  }\n              authWallTarget =\n                AccountTarget\n                  { targetId = \"wd01-auth-wall\"\n                  , targetLabel = \"COL-WD01 Simulated Turnstile Wall\"\n                  , targetVendor = OpenAiChatGpt\n                  , targetUrl = \"http://127.0.0.1:\" <> T.pack (show fixturePort) <> \"/auth-wall\"\n                  , targetCdpPort = Nothing\n                  , targetWirePattern = Just \"/api/\"\n                  , targetDomSelector = \"body\"\n                  }"
      , "      browserCfg =\n        baseBrowser\n          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostQCO\n          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortQCO\n          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchQCO\n          , navigationWaitMsBC = min 1200 baseBrowser.navigationWaitMsBC\n          , fixtureHostBC = cliOpts.fixtureHostQCO <|> baseBrowser.fixtureHostBC\n          , fixtureBindHostBC = cliOpts.fixtureBindQCO <|> baseBrowser.fixtureBindHostBC\n          , fixturePortBC = cliOpts.fixturePortQCO <|> baseBrowser.fixturePortBC\n          }\n      cycleCount = max 1 cliOpts.cyclesQCO\n\n  eiPlan <- planFixtureEndpoint browserCfg\n  plan <-\n    case eiPlan of\n      Left planErr -> failQualify planErr\n      Right p -> pure p\n\n  withFixtureServerPlan plan $ \\fe -> do\n    putStrLn $\n      \"@[qualify-cdp] starting live qualification (cdp=\"\n        <> T.unpack browserCfg.cdpHostBC\n        <> \":\"\n        <> show browserCfg.cdpPortBC\n        <> \", fixtureBind=\"\n        <> T.unpack fe.feBindHost\n        <> \":\"\n        <> show fe.fePort\n        <> \", callbackUrl=\"\n        <> T.unpack fe.feBaseUrl\n        <> \", cycles=\"\n        <> show cycleCount\n        <> \")...\"\n\n    withManagedBrowser browserCfg $ do\n      eiAnchor <- ensureAnchorTab browserCfg\n      case eiAnchor of\n        Left err -> failQualify (\"Failed ensuring anchor tab: \" <> renderCdpError err)\n        Right () -> do\n          verifyFixtureReachable browserCfg fe\n          baselinePages <- countPageTargets browserCfg\n          let chatTarget =\n                AccountTarget\n                  { targetId = \"wd01-spa-fixture\"\n                  , targetLabel = \"Embedded SPA Chat Fixture\"\n                  , targetVendor = ProbeVendor\n                  , targetUrl = fe.feBaseUrl <> \"/chat\"\n                  , targetCdpHost = Nothing\n                  , targetCdpPort = Nothing\n                  , targetWirePattern = Just \"/api/\"\n                  , targetDomSelector = \"#chat-root\"\n                  }\n              authWallTarget =\n                AccountTarget\n                  { targetId = \"wd01-auth-wall\"\n                  , targetLabel = \"Simulated Turnstile Wall\"\n                  , targetVendor = OpenAiChatGpt\n                  , targetUrl = fe.feBaseUrl <> \"/auth-wall\"\n                  , targetCdpHost = Nothing\n                  , targetCdpPort = Nothing\n                  , targetWirePattern = Just \"/api/\"\n                  , targetDomSelector = \"body\"\n                  }"
      )
      , ( "                \"@[qualify-cdp] QUALIFICATION PASSED (COL-WD01): \""
      , "                \"@[qualify-cdp] QUALIFICATION PASSED (COL-WD02-A): \""
      )
      , ( "failQualify :: Text -> IO a"
      , "verifyFixtureReachable :: BrowserConfig -> FixtureEndpoint -> IO ()\nverifyFixtureReachable cfg fe = do\n  let healthUrl = fe.feBaseUrl <> \"/healthz\"\n  eiProbe <-\n    withEphemeralTab cfg $ \\_ sess -> do\n      eiNav <- navigateAndSettle sess cfg healthUrl\n      case eiNav of\n        Left err -> pure $ Left err\n        Right () -> evalJsText sess cfg.commandTimeoutMsBC \"String(document.body && document.body.innerText || '')\"\n  case eiProbe of\n    Right bodyTxt\n      | \"ok\" `T.isInfixOf` bodyTxt -> pure ()\n      | otherwise ->\n          failQualify\n            ( \"Chromium reached \"\n                <> healthUrl\n                <> \" but received unexpected payload: \"\n                <> bodyTxt\n            )\n    Left err ->\n      failQualify (renderSplitHostDiagnostic cfg fe healthUrl (renderCdpError err))\n\nrenderSplitHostDiagnostic :: BrowserConfig -> FixtureEndpoint -> Text -> Text -> Text\nrenderSplitHostDiagnostic cfg fe healthUrl rawErr =\n  T.intercalate\n    \"\\n  \"\n    [ \"Chromium at \"\n        <> cfg.cdpHostBC\n        <> \":\"\n        <> T.pack (show cfg.cdpPortBC)\n        <> \" could not reach Host_A fixture server at \"\n        <> healthUrl\n        <> \" (\"\n        <> rawErr\n        <> \").\"\n    , \"Host_A / Host_B remediation options:\"\n    , \"1. Direct LAN/VPN between Host_A and Host_B: pass --cdp-host <HOST_B> (or browser.cdpHost in config.yaml) so Host_A advertises its routable IP, and open/pin --fixture-port <PORT> if Host_A runs a firewall (or override --fixture-host <HOST_A_IP>).\"\n    , \"2. SSH tunnel (where Chromium on Host_B sees 127.0.0.1): pin --fixture-port 18885 (or browser.fixturePort: 18885) and add reverse forwarding '-R 18885:127.0.0.1:18885' to your ssh command (currently bound on \"\n        <> fe.feBindHost\n        <> \":\"\n        <> T.pack (show fe.fePort)\n        <> \").\"\n    ]\n\nfailQualify :: Text -> IO a"
      )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "data DaemonCliOpts = DaemonCliOpts {\n    cyclesDCO :: Maybe Int\n  , intervalSecDCO :: Maybe Int\n  , cdpPortDCO :: Maybe Int\n  , autoLaunchDCO :: Bool\n  }\n  deriving stock (Show)\n\ndata SyncOnceCliOpts = SyncOnceCliOpts {\n    targetUrlSCO :: Maybe Text\n  , cdpPortSCO :: Maybe Int\n  , wirePatternSCO :: Maybe Text\n  , domSelectorSCO :: Maybe Text\n  , autoLaunchSCO :: Bool\n  }\n  deriving stock (Show)\n\ndata QualifyCdpCliOpts = QualifyCdpCliOpts {\n    cdpPortQCO :: Maybe Int\n  , cyclesQCO :: Int\n  , intervalSecQCO :: Int\n  , autoLaunchQCO :: Bool\n  }\n  deriving stock (Show)"
      , "data DaemonCliOpts = DaemonCliOpts {\n    cyclesDCO :: Maybe Int\n  , intervalSecDCO :: Maybe Int\n  , cdpHostDCO :: Maybe Text\n  , cdpPortDCO :: Maybe Int\n  , autoLaunchDCO :: Bool\n  }\n  deriving stock (Show)\n\ndata SyncOnceCliOpts = SyncOnceCliOpts {\n    targetUrlSCO :: Maybe Text\n  , cdpHostSCO :: Maybe Text\n  , cdpPortSCO :: Maybe Int\n  , wirePatternSCO :: Maybe Text\n  , domSelectorSCO :: Maybe Text\n  , autoLaunchSCO :: Bool\n  }\n  deriving stock (Show)\n\ndata QualifyCdpCliOpts = QualifyCdpCliOpts {\n    cdpHostQCO :: Maybe Text\n  , cdpPortQCO :: Maybe Int\n  , cyclesQCO :: Int\n  , intervalSecQCO :: Int\n  , autoLaunchQCO :: Bool\n  , fixtureHostQCO :: Maybe Text\n  , fixtureBindQCO :: Maybe Text\n  , fixturePortQCO :: Maybe Int\n  }\n  deriving stock (Show)"
      )
      , ( "daemonOptsP :: Parser Command\ndaemonOptsP =\n  fmap DaemonCmd $\n    DaemonCliOpts\n      <$> optional (option auto (long \"cycles\" <> metavar \"N\" <> help \"Stop after N poll cycles (default: continuous).\"))\n      <*> optional (option auto (long \"interval\" <> metavar \"SEC\" <> help \"Override poll interval in seconds.\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if CDP port is not listening.\")\n\nsyncOnceOptsP :: Parser Command\nsyncOnceOptsP =\n  fmap SyncOnceCmd $\n    SyncOnceCliOpts\n      <$> optional (strOption (long \"url\" <> metavar \"URL\" <> help \"Ad-hoc URL to interrogate in an ephemeral tab.\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> optional (strOption (long \"wire-pattern\" <> metavar \"PAT\" <> help \"Pipe-separated URL substrings for CDP response capture.\"))\n      <*> optional (strOption (long \"selector\" <> metavar \"CSS\" <> help \"CSS selector for post-hydration DOM extraction.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if CDP port is not listening.\")\n\nqualifyCdpOptsP :: Parser Command\nqualifyCdpOptsP =\n  fmap QualifyCdpCmd $\n    QualifyCdpCliOpts\n      <$> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> option auto (long \"cycles\" <> value 3 <> showDefault <> metavar \"N\" <> help \"Number of SPA qualification cycles.\")\n      <*> option auto (long \"interval\" <> value 1 <> showDefault <> metavar \"SEC\" <> help \"Delay in seconds between qualification cycles.\")\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if CDP port is not listening.\")"
      , "daemonOptsP :: Parser Command\ndaemonOptsP =\n  fmap DaemonCmd $\n    DaemonCliOpts\n      <$> optional (option auto (long \"cycles\" <> metavar \"N\" <> help \"Stop after N poll cycles (default: continuous).\"))\n      <*> optional (option auto (long \"interval\" <> metavar \"SEC\" <> help \"Override poll interval in seconds.\"))\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n\nsyncOnceOptsP :: Parser Command\nsyncOnceOptsP =\n  fmap SyncOnceCmd $\n    SyncOnceCliOpts\n      <$> optional (strOption (long \"url\" <> metavar \"URL\" <> help \"Ad-hoc URL to interrogate in an ephemeral tab.\"))\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> optional (strOption (long \"wire-pattern\" <> metavar \"PAT\" <> help \"Pipe-separated URL substrings for CDP response capture.\"))\n      <*> optional (strOption (long \"selector\" <> metavar \"CSS\" <> help \"CSS selector for post-hydration DOM extraction.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n\nqualifyCdpOptsP :: Parser Command\nqualifyCdpOptsP =\n  fmap QualifyCdpCmd $\n    QualifyCdpCliOpts\n      <$> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> option auto (long \"cycles\" <> value 3 <> showDefault <> metavar \"N\" <> help \"Number of SPA qualification cycles.\")\n      <*> option auto (long \"interval\" <> value 1 <> showDefault <> metavar \"SEC\" <> help \"Delay in seconds between qualification cycles.\")\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      )
      ]
    )
  , ( "src/Options/ConfFile.hs"
    , [ ( "  , navigationWaitMs :: Maybe Int\n  , maxNetworkBufferMb :: Maybe Int\n  }\n  deriving stock (Show, Generic)\n\ndata ProbeTargetOpts = ProbeTargetOpts {\n    id :: Maybe Text\n  , label :: Maybe Text\n  , vendor :: Maybe Text\n  , url :: Text\n  , cdpPort :: Maybe Int"
      , "  , navigationWaitMs :: Maybe Int\n  , maxNetworkBufferMb :: Maybe Int\n  , rewriteWsEndpoint :: Maybe Bool\n  , fixtureBindHost :: Maybe Text\n  , fixtureHost :: Maybe Text\n  , fixturePort :: Maybe Int\n  }\n  deriving stock (Show, Generic)\n\ndata ProbeTargetOpts = ProbeTargetOpts {\n    id :: Maybe Text\n  , label :: Maybe Text\n  , vendor :: Maybe Text\n  , url :: Text\n  , cdpHost :: Maybe Text\n  , cdpPort :: Maybe Int"
      )
      , ( "defaultConfName :: FilePath"
      , "defaultBrowserOpts :: BrowserOpts\ndefaultBrowserOpts =\n  BrowserOpts\n    { cdpHost = Nothing\n    , cdpPort = Nothing\n    , binary = Nothing\n    , profileDir = Nothing\n    , autoLaunch = Nothing\n    , headless = Nothing\n    , commandTimeoutMs = Nothing\n    , navigationWaitMs = Nothing\n    , maxNetworkBufferMb = Nothing\n    , rewriteWsEndpoint = Nothing\n    , fixtureBindHost = Nothing\n    , fixtureHost = Nothing\n    , fixturePort = Nothing\n    }\n\ndefaultFileOptions :: FileOptions\ndefaultFileOptions =\n  FileOptions\n    { debug = Nothing\n    , primaryLocale = Nothing\n    , db = Nothing\n    , server = Nothing\n    , jwt = Nothing\n    , cors = Nothing\n    , s3store = Nothing\n    , browser = Nothing\n    , daemon = Nothing\n    }\n\ndefaultConfName :: FilePath"
      )
      ]
    )
  , ( "src/Options.hs"
    , [ ( "    mconf bo.navigationWaitMs $ \\nVal s -> s { Cfg.navigationWaitMsBC = nVal }\n    mconf bo.maxNetworkBufferMb $ \\nVal s -> s { Cfg.maxNetworkBufferMbBC = nVal }\n    pure $ Right ()"
      , "    mconf bo.navigationWaitMs $ \\nVal s -> s { Cfg.navigationWaitMsBC = nVal }\n    mconf bo.maxNetworkBufferMb $ \\nVal s -> s { Cfg.maxNetworkBufferMbBC = nVal }\n    mconf bo.rewriteWsEndpoint $ \\nVal s -> s { Cfg.rewriteWsEndpointBC = Just nVal }\n    mconf bo.fixtureBindHost $ \\nVal s -> s { Cfg.fixtureBindHostBC = Just nVal }\n    mconf bo.fixtureHost $ \\nVal s -> s { Cfg.fixtureHostBC = Just nVal }\n    mconf bo.fixturePort $ \\nVal s -> s { Cfg.fixturePortBC = Just nVal }\n    pure $ Right ()"
      )
      , ( "          , Cfg.ptcUrl = pto.url\n          , Cfg.ptcCdpPort = pto.cdpPort"
      , "          , Cfg.ptcUrl = pto.url\n          , Cfg.ptcCdpHost = pto.cdpHost\n          , Cfg.ptcCdpPort = pto.cdpPort"
      )
      ]
    )
  , ( "test/Wd01.hs"
    , [ ( "              , Fo.navigationWaitMs = Just 1800\n              , Fo.maxNetworkBufferMb = Just 32\n              }"
      , "              , Fo.navigationWaitMs = Just 1800\n              , Fo.maxNetworkBufferMb = Just 32\n              , Fo.rewriteWsEndpoint = Nothing\n              , Fo.fixtureBindHost = Nothing\n              , Fo.fixtureHost = Nothing\n              , Fo.fixturePort = Nothing\n              }"
      )
      , ( "                        , Fo.url = \"https://chatgpt.com\"\n                        , Fo.cdpPort = Nothing"
      , "                        , Fo.url = \"https://chatgpt.com\"\n                        , Fo.cdpHost = Nothing\n                        , Fo.cdpPort = Nothing"
      )
      , ( "                , targetUrl = \"https://mock.vendor.local/chat\"\n                , targetCdpPort = Nothing"
      , "                , targetUrl = \"https://mock.vendor.local/chat\"\n                , targetCdpHost = Nothing\n                , targetCdpPort = Nothing"
      )
      , ( "                , targetUrl = \"https://mock.vendor.local/auth-wall\"\n                , targetCdpPort = Nothing"
      , "                , targetUrl = \"https://mock.vendor.local/auth-wall\"\n                , targetCdpHost = Nothing\n                , targetCdpPort = Nothing"
      )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "import Test.Hspec (hspec)\nimport qualified Wd01\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests"
      , "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests"
      )
      ]
    )
  ]

applyEdit :: FilePath -> T.Text -> (T.Text, T.Text) -> IO T.Text
applyEdit path body (old, new)
  | T.count old body /= 1 =
      die ("Missing or ambiguous baseline anchor in " ++ path ++ ": " ++ T.unpack old)
  | otherwise = pure (T.replace old new body)

walk :: FilePath -> IO [FilePath]
walk root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      names <- sort <$> listDirectory root
      fmap concat $ forM names $ \n -> do
        let p = root </> n
        directory <- doesDirectoryExist p
        if directory then walk p else pure [p]

main :: IO ()
main = do
  args <- getArgs
  (repo, mode) <- case args of
    [r, m] | m `elem` ["--check", "--apply"] -> (,) <$> makeAbsolute r <*> pure m
    _ -> die "usage: runghc ci/integrate_02a.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "src/Collector/Infra/Browser/Endpoint.hs"
  unless exists (die "Run from extracted col-wd02a directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "src/Collector/Infra/Browser/CdpClient.hs"
    , "src/Collector/Infra/Browser/TabSession.hs"
    , "src/Collector/Test/FixtureServer.hs"
    , "src/Commands/Qualify.hs"
    , "test/Wd01.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing COL-WD01 baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD02-A" readme) (die "COL-WD02-A already applied in target README.md")
  unless (BS.isInfixOf "COL-WD01" readme) (die "Expected COL-WD01 README; verify baseline checkout")

  patched <- forM edits $ \(p, changes) -> do
    old <- BS.readFile (repo </> p)
    decoded <- either (die . show) pure (E.decodeUtf8' old)
    let normalized = T.replace "\r\n" "\n" decoded
    updated <- foldEdits p normalized changes
    pure (p, Just old, E.encodeUtf8 updated)

  paths <- concat <$> mapM walk ["src", "examples", "docs", "test", "ci"]
  let replaceAllowed = ["examples/config.yaml"]
  copies <- forM paths $ \p -> do
    present <- doesFileExist (repo </> p)
    when (present && p `notElem` replaceAllowed) (die ("Unexpected existing file: " ++ p))
    old <- if present then Just <$> BS.readFile (repo </> p) else pure Nothing
    new <- BS.readFile p
    pure (p, old, new)

  let changes = patched ++ copies
  forM_ changes $ \(p, _, _) -> putStrLn p

  when (mode == "--apply") $ do
    forM_ changes $ \(p, old, _) -> do
      present <- doesFileExist (repo </> p)
      now <- if present then Just <$> BS.readFile (repo </> p) else pure Nothing
      unless (now == old) (die ("Destination changed during preflight: " ++ p))

    forM_ changes $ \(p, _, new) -> do
      createDirectoryIfMissing True (takeDirectory (repo </> p))
      BS.writeFile (repo </> p) new

  putStrLn
    ( show (length changes)
        ++ " files "
        ++ if mode == "--apply"
          then "installed; run 'stack build' and 'stack test'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es
