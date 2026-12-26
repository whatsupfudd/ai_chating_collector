module Commands.Qualify
  ( qualifyCdpCmd
  ) where

import Collector.Core.Config (BrowserConfig (..), DaemonConfig (..))
import Collector.Core.Types
  ( AccountTarget (..)
  , AuthStatus (..)
  , CapturedWireFrame (..)
  , InterrogationBundle (..)
  , InterrogationReport (..)
  , SyncError (..)
  , VendorId (..)
  , renderCdpError
  )
import Collector.Infra.Browser.CdpClient (CdpTargetInfo (..), evalJsText, listTargets)
import Collector.Infra.Browser.Endpoint (planFixtureEndpoint)
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Infra.Browser.TabSession (ensureAnchorTab, navigateAndSettle, withEphemeralTab)
import Collector.Orchestration.DaemonLoop
  ( CycleSummary (..)
  , TargetOutcome (..)
  , newDaemonHandle
  , runDaemonLoop
  , runSingleCycle
  )
import Collector.Test.FixtureServer
  ( FixtureEndpoint (..)
  , expectedFixtureConversationId
  , withFixtureServerPlan
  )
import Collector.Vendors.Probe.Driver (driverForVendor)
import Control.Applicative ((<|>))
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import Options.Cli (QualifyCdpCliOpts (..))
import qualified Options.Runtime as Rto
import System.Exit (exitFailure)

qualifyCdpCmd :: QualifyCdpCliOpts -> Rto.RunOptions -> IO ()
qualifyCdpCmd cliOpts rtOpts = do
  let baseBrowser = rtOpts.browserConf
      browserCfg =
        baseBrowser
          { cdpHostBC = maybe baseBrowser.cdpHostBC id cliOpts.cdpHostQCO
          , cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortQCO
          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchQCO
          , navigationWaitMsBC = min 1200 baseBrowser.navigationWaitMsBC
          , fixtureHostBC = cliOpts.fixtureHostQCO <|> baseBrowser.fixtureHostBC
          , fixtureBindHostBC = cliOpts.fixtureBindQCO <|> baseBrowser.fixtureBindHostBC
          , fixturePortBC = cliOpts.fixturePortQCO <|> baseBrowser.fixturePortBC
          }
      cycleCount = max 1 cliOpts.cyclesQCO

  eiPlan <- planFixtureEndpoint browserCfg
  plan <-
    case eiPlan of
      Left planErr -> failQualify planErr
      Right p -> pure p

  withFixtureServerPlan plan $ \fe -> do
    putStrLn $
      "@[qualify-cdp] starting live qualification (cdp="
        <> T.unpack browserCfg.cdpHostBC
        <> ":"
        <> show browserCfg.cdpPortBC
        <> ", fixtureBind="
        <> T.unpack fe.feBindHost
        <> ":"
        <> show fe.fePort
        <> ", callbackUrl="
        <> T.unpack fe.feBaseUrl
        <> ", cycles="
        <> show cycleCount
        <> ")..."

    withManagedBrowser browserCfg $ do
      eiAnchor <- ensureAnchorTab browserCfg
      case eiAnchor of
        Left err -> failQualify ("Failed ensuring anchor tab: " <> renderCdpError err)
        Right () -> do
          verifyFixtureReachable browserCfg fe
          baselinePages <- countPageTargets browserCfg
          let chatTarget =
                AccountTarget
                  { targetId = "wd01-spa-fixture"
                  , targetLabel = "Embedded SPA Chat Fixture"
                  , targetVendor = ProbeVendor
                  , targetUrl = fe.feBaseUrl <> "/chat"
                  , targetCdpHost = Nothing
                  , targetCdpPort = Nothing
                  , targetWirePattern = Just "/api/"
                  , targetDomSelector = "#chat-root"
                  }
              authWallTarget =
                AccountTarget
                  { targetId = "wd01-auth-wall"
                  , targetLabel = "Simulated Turnstile Wall"
                  , targetVendor = OpenAiChatGpt
                  , targetUrl = fe.feBaseUrl <> "/auth-wall"
                  , targetCdpHost = Nothing
                  , targetCdpPort = Nothing
                  , targetWirePattern = Just "/api/"
                  , targetDomSelector = "body"
                  }
              daemonCfg =
                DaemonConfig
                  { pollIntervalSecDC = max 0 cliOpts.intervalSecQCO
                  , jitterSecDC = 0
                  , threadPacingMsDC = 50
                  , maxCyclesDC = Just cycleCount
                  , targetsDC = []
                  }

          handle <- newDaemonHandle
          summaries <- runDaemonLoop handle browserCfg daemonCfg driverForVendor [chatTarget]
          if length summaries /= cycleCount
            then failQualify ("Expected " <> T.pack (show cycleCount) <> " completed cycles, got " <> T.pack (show (length summaries)))
            else pure ()

          hashes <- mapM validateChatCycle summaries
          case nub hashes of
            [_singleStableHash] -> pure ()
            other ->
              failQualify ("Content SHA-256 drifted across identical SPA cycles: " <> T.pack (show other))

          eiAuthCycle <- runSingleCycle handle (cycleCount + 1) browserCfg 0 driverForVendor [authWallTarget]
          case eiAuthCycle of
            Left err -> failQualify ("Auth-wall probe failed at CDP layer: " <> renderCdpError err)
            Right authSummary ->
              case authSummary.cycleOutcomesCS of
                [TargetFailure _ (SyncAuthRequired OpenAiChatGpt reason)]
                  | "cloudflare" `T.isInfixOf` reason -> pure ()
                other ->
                  failQualify ("Expected SyncAuthRequired cloudflare detection, got: " <> T.pack (show other))

          finalPages <- countPageTargets browserCfg
          if finalPages /= baselinePages
            then
              failQualify
                ( "Ephemeral tab leak detected: baseline page targets="
                    <> T.pack (show baselinePages)
                    <> ", final page targets="
                    <> T.pack (show finalPages)
                )
            else
              putStrLn $
                "@[qualify-cdp] QUALIFICATION PASSED (COL-WD02-A): "
                  <> show cycleCount
                  <> " SPA cycle(s) + auth-wall check verified, 2/2 wire JSON payloads captured per cycle, page targets steady at "
                  <> show finalPages
                  <> "."

countPageTargets :: BrowserConfig -> IO Int
countPageTargets cfg = do
  eiTargets <- listTargets cfg
  case eiTargets of
    Left err -> failQualify ("Unable to list CDP targets: " <> renderCdpError err)
    Right ts -> pure (length [t | t <- ts, t.targetTypeTI == "page"])

validateChatCycle :: CycleSummary -> IO Text
validateChatCycle cs =
  case cs.cycleOutcomesCS of
    [TargetSuccess bundle] -> do
      let rep = bundle.bundleReport
          urls = map (.urlWF) bundle.bundleWireFrames
      if rep.reportAuth /= AuthOk
        then failQualify ("Expected AuthOk, got " <> T.pack (show rep.reportAuth))
        else pure ()
      if length bundle.bundleWireFrames < 2
        then failQualify ("Expected >=2 wire frames, got " <> T.pack (show (length bundle.bundleWireFrames)) <> " (" <> T.pack (show urls) <> ")")
        else pure ()
      if not (any ("/api/conversations" `T.isInfixOf`) urls)
        then failQualify "Missing /api/conversations wire capture"
        else pure ()
      if not (any (expectedFixtureConversationId `T.isInfixOf`) urls)
        then failQualify "Missing /api/conversation/<id> wire capture"
        else pure ()
      if not ("Unified non-alternating sequence confirmed via CDP." `T.isInfixOf` bundle.bundleDomText)
        then failQualify ("Hydrated DOM missing rendered assistant message: " <> bundle.bundleDomText)
        else pure ()
      pure rep.reportContentSha256
    other ->
      failQualify ("Unexpected cycle outcomes: " <> T.pack (show other))

verifyFixtureReachable :: BrowserConfig -> FixtureEndpoint -> IO ()
verifyFixtureReachable cfg fe = do
  let healthUrl = fe.feBaseUrl <> "/healthz"
  eiProbe <-
    withEphemeralTab cfg $ \_ sess -> do
      eiNav <- navigateAndSettle sess cfg healthUrl
      case eiNav of
        Left err -> pure $ Left err
        Right () -> evalJsText sess cfg.commandTimeoutMsBC "String(document.body && document.body.innerText || '')"
  case eiProbe of
    Right bodyTxt
      | "ok" `T.isInfixOf` bodyTxt -> pure ()
      | otherwise ->
          failQualify
            ( "Chromium reached "
                <> healthUrl
                <> " but received unexpected payload: "
                <> bodyTxt
            )
    Left err ->
      failQualify (renderSplitHostDiagnostic cfg fe healthUrl (renderCdpError err))

renderSplitHostDiagnostic :: BrowserConfig -> FixtureEndpoint -> Text -> Text -> Text
renderSplitHostDiagnostic cfg fe healthUrl rawErr =
  T.intercalate
    "\n  "
    [ "Chromium at "
        <> cfg.cdpHostBC
        <> ":"
        <> T.pack (show cfg.cdpPortBC)
        <> " could not reach Host_A fixture server at "
        <> healthUrl
        <> " ("
        <> rawErr
        <> ")."
    , "Host_A / Host_B remediation options:"
    , "1. Direct LAN/VPN between Host_A and Host_B: pass --cdp-host <HOST_B> (or browser.cdpHost in config.yaml) so Host_A advertises its routable IP, and open/pin --fixture-port <PORT> if Host_A runs a firewall (or override --fixture-host <HOST_A_IP>)."
    , "2. SSH tunnel (where Chromium on Host_B sees 127.0.0.1): pin --fixture-port 18885 (or browser.fixturePort: 18885) and add reverse forwarding '-R 18885:127.0.0.1:18885' to your ssh command (currently bound on "
        <> fe.feBindHost
        <> ":"
        <> T.pack (show fe.fePort)
        <> ")."
    ]

failQualify :: Text -> IO a
failQualify msg = do
  putStrLn $ "@[qualify-cdp] QUALIFICATION FAILED: " <> T.unpack msg
  exitFailure
