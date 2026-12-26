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
import Collector.Infra.Browser.CdpClient (CdpTargetInfo (..), listTargets)
import Collector.Infra.Browser.Launcher (withManagedBrowser)
import Collector.Infra.Browser.TabSession (ensureAnchorTab)
import Collector.Orchestration.DaemonLoop
  ( CycleSummary (..)
  , TargetOutcome (..)
  , newDaemonHandle
  , runDaemonLoop
  , runSingleCycle
  )
import Collector.Test.FixtureServer (expectedFixtureConversationId, withFixtureServer)
import Collector.Vendors.Probe.Driver (driverForVendor)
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
          { cdpPortBC = maybe baseBrowser.cdpPortBC id cliOpts.cdpPortQCO
          , autoLaunchBC = baseBrowser.autoLaunchBC || cliOpts.autoLaunchQCO
          , navigationWaitMsBC = min 1200 baseBrowser.navigationWaitMsBC
          }
      cycleCount = max 1 cliOpts.cyclesQCO

  putStrLn $
    "@[qualify-cdp] starting COL-WD01 live qualification (cdp="
      <> T.unpack browserCfg.cdpHostBC
      <> ":"
      <> show browserCfg.cdpPortBC
      <> ", cycles="
      <> show cycleCount
      <> ")..."

  withFixtureServer $ \fixturePort ->
    withManagedBrowser browserCfg $ do
      eiAnchor <- ensureAnchorTab browserCfg
      case eiAnchor of
        Left err -> failQualify ("Failed ensuring anchor tab: " <> renderCdpError err)
        Right () -> do
          baselinePages <- countPageTargets browserCfg
          let chatTarget =
                AccountTarget
                  { targetId = "wd01-spa-fixture"
                  , targetLabel = "COL-WD01 Embedded SPA Chat Fixture"
                  , targetVendor = ProbeVendor
                  , targetUrl = "http://127.0.0.1:" <> T.pack (show fixturePort) <> "/chat"
                  , targetCdpPort = Nothing
                  , targetWirePattern = Just "/api/"
                  , targetDomSelector = "#chat-root"
                  }
              authWallTarget =
                AccountTarget
                  { targetId = "wd01-auth-wall"
                  , targetLabel = "COL-WD01 Simulated Turnstile Wall"
                  , targetVendor = OpenAiChatGpt
                  , targetUrl = "http://127.0.0.1:" <> T.pack (show fixturePort) <> "/auth-wall"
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
                "@[qualify-cdp] QUALIFICATION PASSED (COL-WD01): "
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

failQualify :: Text -> IO a
failQualify msg = do
  putStrLn $ "@[qualify-cdp] QUALIFICATION FAILED: " <> T.unpack msg
  exitFailure
