{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.Probe.Driver
  ( probeDriver
  , driverForVendor
  , computeContentSha256
  ) where

import Collector.Core.Config (BrowserConfig (..), withTargetEndpoint)
import Collector.Core.Provider (VendorDriver (..))
import Collector.Core.Types
  ( AccountTarget (..)
  , AuthStatus (..)
  , CapturedWireFrame (..)
  , CdpError (..)
  , InterrogationBundle (..)
  , InterrogationReport (..)
  , SyncError (..)
  , VendorId (..)
  )
import Collector.Infra.Browser.CdpClient (CdpSession, evalJsText)
import Collector.Infra.Browser.TabSession (navigateAndSettle, withEphemeralTab, withNetworkTap)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), eitherDecodeStrict, withObject, (.:), (.:?))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (diffUTCTime, getCurrentTime)
import GHC.Generics (Generic)

data DomProbePayload = DomProbePayload
  { dppFinalUrl :: Text
  , dppTitle :: Text
  , dppAuthChallenge :: Maybe Text
  , dppDomHtml :: Text
  , dppDomText :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DomProbePayload where
  parseJSON = withObject "DomProbePayload" $ \o ->
    DomProbePayload
      <$> (fromMaybe "" <$> (o .:? "finalUrl"))
      <*> (fromMaybe "" <$> (o .:? "title"))
      <*> (o .:? "authChallenge")
      <*> (fromMaybe "" <$> (o .:? "domHtml"))
      <*> (o .: "domText")

probeDriver :: VendorId -> VendorDriver
probeDriver v =
  VendorDriver
    { driverVendor = v
    , interrogateTarget = interrogateWithCdp
    }

driverForVendor :: VendorId -> VendorDriver
driverForVendor = probeDriver

interrogateWithCdp :: BrowserConfig -> AccountTarget -> IO (Either SyncError InterrogationBundle)
interrogateWithCdp baseCfg tgt = do
  let cfg = withTargetEndpoint baseCfg tgt
      urlMatcher = buildWireMatcher tgt.targetWirePattern
  startedAt <- getCurrentTime
  eiResult <-
    withEphemeralTab cfg $ \_ sess ->
      withNetworkTap sess cfg urlMatcher $ do
        eiNav <- navigateAndSettle sess cfg tgt.targetUrl
        case eiNav of
          Left err -> pure $ Left err
          Right () -> inspectHydratedDom sess cfg.commandTimeoutMsBC tgt.targetDomSelector

  finishedAt <- getCurrentTime
  let elapsedMs = max 0 (round (diffUTCTime finishedAt startedAt * 1000))
  case eiResult of
    Left cdpErr -> pure $ Left (SyncCdpError cdpErr)
    Right (domPayload, wireFrames) ->
      let authSt =
            case domPayload.dppAuthChallenge of
              Just reason | not (T.null (T.strip reason)) -> AuthChallenge (T.strip reason)
              _ -> AuthOk
          wireBytes = sum [BS.length (TE.encodeUtf8 f.bodyWF) | f <- wireFrames]
          digest = computeContentSha256 domPayload.dppDomText wireFrames
          report =
            InterrogationReport
              { reportTargetId = tgt.targetId
              , reportVendor = tgt.targetVendor
              , reportRequestedUrl = tgt.targetUrl
              , reportFinalUrl =
                  if T.null domPayload.dppFinalUrl then tgt.targetUrl else domPayload.dppFinalUrl
              , reportPageTitle = domPayload.dppTitle
              , reportAuth = authSt
              , reportWireFrameCount = length wireFrames
              , reportWireBytes = wireBytes
              , reportDomChars = T.length domPayload.dppDomHtml
              , reportContentSha256 = digest
              , reportElapsedMs = elapsedMs
              , reportCapturedAt = finishedAt
              }
          bundle =
            InterrogationBundle
              { bundleReport = report
              , bundleWireFrames = wireFrames
              , bundleDomHtml = domPayload.dppDomHtml
              , bundleDomText = domPayload.dppDomText
              }
       in case authSt of
            AuthChallenge reason ->
              pure $ Left (SyncAuthRequired tgt.targetVendor reason)
            _ ->
              pure $ Right bundle

buildWireMatcher :: Maybe Text -> (Text -> Bool)
buildWireMatcher mbPat =
  case mbPat of
    Nothing -> defaultApiMatcher
    Just rawPat
      | T.null (T.strip rawPat) -> defaultApiMatcher
      | otherwise ->
          let tokens = filter (not . T.null) (map T.strip (T.splitOn "|" rawPat))
           in \u -> any (`T.isInfixOf` u) tokens
  where
    defaultApiMatcher u =
      any
        (`T.isInfixOf` u)
        [ "/api/"
        , "/backend-api/"
        , "/async/"
        , "udm=50"
        , "batchexecute"
        ]

inspectHydratedDom :: CdpSession -> Int -> Text -> IO (Either CdpError DomProbePayload)
inspectHydratedDom sess timeoutMs rawSelector = do
  let selector =
        if T.null (T.strip rawSelector)
          then "main, #rcnt, body"
          else T.strip rawSelector
      escapedSel = escapeJsSingleQuoted selector
      jsExpr =
        T.unlines
          [ "(() => {"
          , "  const href = String(window.location && window.location.href || '');"
          , "  const title = String(document.title || '');"
          , "  let authChallenge = null;"
          , "  if (title.includes('Just a moment') || document.querySelector('#challenge-running, iframe[src*=\"challenges.cloudflare.com\"]')) {"
          , "    authChallenge = 'cloudflare_turnstile_challenge';"
          , "  } else if (href.includes('accounts.google.com/ServiceLogin') || href.includes('accounts.google.com/v3/signin')) {"
          , "    authChallenge = 'google_login_redirect';"
          , "  } else if (href.includes('/auth/login') || href.endsWith('/login')) {"
          , "    authChallenge = 'vendor_login_redirect';"
          , "  }"
          , "  const root = document.querySelector('" <> escapedSel <> "') || document.body || document.documentElement;"
          , "  const domHtml = root ? String(root.outerHTML || '') : '';"
          , "  const domText = root ? String(root.innerText || root.textContent || '') : '';"
          , "  return JSON.stringify({ finalUrl: href, title, authChallenge, domHtml, domText });"
          , "})()"
          ]
  eiJsonTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiJsonTxt of
    Left err -> Left err
    Right jsonTxt ->
      case eitherDecodeStrict (TE.encodeUtf8 jsonTxt) of
        Left decodeErr ->
          Left (CdpUnexpectedPayload ("Failed decoding DOM probe JSON: " <> T.pack decodeErr))
        Right payload -> Right payload

escapeJsSingleQuoted :: Text -> Text
escapeJsSingleQuoted =
  T.replace "\n" " "
    . T.replace "\r" " "
    . T.replace "'" "\\'"
    . T.replace "\\" "\\\\"

computeContentSha256 :: Text -> [CapturedWireFrame] -> Text
computeContentSha256 domText wireFrames =
  let normalizedDom = T.unwords (T.words domText)
      wireSummary = T.intercalate "\n" [f.urlWF <> ":" <> f.bodyWF | f <- wireFrames]
      material =
        if not (T.null normalizedDom)
          then normalizedDom <> "\n---wire---\n" <> wireSummary
          else wireSummary
   in TE.decodeUtf8 (B16.encode (SHA256.hash (TE.encodeUtf8 material)))
