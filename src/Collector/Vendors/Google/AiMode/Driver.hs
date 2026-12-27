{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}

module Collector.Vendors.Google.AiMode.Driver
  ( AiModeThreadCapture (..)
  , aiModeWireUrlPredicate
  , selectAiModeCandidates
  , discoverAiModeSidebar
  , captureAiModeThread
  ) where

import Collector.Core.Config (BrowserConfig (..))
import Collector.Core.Types
  ( CapturedWireFrame (..)
  , CdpError (..)
  , SyncError (..)
  , VendorId (..)
  )
import Collector.Infra.Browser.CdpClient (CdpSession, evalJsText)
import Collector.Infra.Browser.TabSession (navigateAndSettle, withNetworkTap)
import Collector.Vendors.Google.AiMode.Decoder
  ( deriveAiModeThreadId
  , isAiModeUrl
  , isIgnoredNoiseUrl
  , serializeAiModeFramesNdjson
  )
import Collector.Vendors.Google.AiMode.Types
  ( AiModeCaptureFrame (..)
  , AiModeSidebarThread (..)
  )
import Data.Aeson (FromJSON (..), eitherDecodeStrict, withObject, (.:), (.:?))
import qualified Data.ByteString as BS
import Data.List (nubBy)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import GHC.Generics (Generic)

data AiModeThreadCapture = AiModeThreadCapture
  { amtcThread :: AiModeSidebarThread
  , amtcFinalUrl :: Text
  , amtcFrames :: [AiModeCaptureFrame]
  , amtcRawNdjson :: BS.ByteString
  , amtcCapturedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data RawSidebarItem = RawSidebarItem
  { rsiUrl :: Text
  , rsiTitle :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON RawSidebarItem where
  parseJSON = withObject "RawSidebarItem" $ \o ->
    RawSidebarItem
      <$> o .: "url"
      <*> (fromMaybe "" <$> (o .:? "title"))

data SidebarProbeResponse = SidebarProbeResponse
  { sprFinalUrl :: Text
  , sprAuthChallenge :: Maybe Text
  , sprItems :: [RawSidebarItem]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON SidebarProbeResponse where
  parseJSON = withObject "SidebarProbeResponse" $ \o ->
    SidebarProbeResponse
      <$> (fromMaybe "" <$> (o .:? "finalUrl"))
      <*> (o .:? "authChallenge")
      <*> (fromMaybe [] <$> (o .:? "items"))

data ThreadDomResponse = ThreadDomResponse
  { tdrFinalUrl :: Text
  , tdrAuthChallenge :: Maybe Text
  , tdrDomHtml :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ThreadDomResponse where
  parseJSON = withObject "ThreadDomResponse" $ \o ->
    ThreadDomResponse
      <$> (fromMaybe "" <$> (o .:? "finalUrl"))
      <*> (o .:? "authChallenge")
      <*> (fromMaybe "" <$> (o .:? "domHtml"))

aiModeWireUrlPredicate :: Maybe Text -> Text -> Bool
aiModeWireUrlPredicate mbCustomPattern urlTxt
  | isIgnoredNoiseUrl urlTxt = False
  | otherwise =
      case mbCustomPattern of
        Just rawPat | not (T.null (T.strip rawPat)) ->
          let tokens = filter (not . T.null) (map T.strip (T.splitOn "|" rawPat))
           in any (`T.isInfixOf` urlTxt) tokens || isAiModeUrl urlTxt
        _ ->
          isAiModeUrl urlTxt || "/search?" `T.isInfixOf` T.toLower urlTxt

-- | Two-tier incremental candidate selection for Google Search AI Mode:
-- always inspect the top-K most recent sidebar threads (since Google Search
-- does not expose sidebar updated_at timestamps) PLUS any newly discovered
-- thread IDs not yet present in PostgreSQL for this account.
selectAiModeCandidates ::
  Int ->
  Set Text ->
  [AiModeSidebarThread] ->
  ([AiModeSidebarThread], [AiModeSidebarThread])
selectAiModeCandidates topK knownThreadIds discovered =
  let k = max 1 topK
      shouldInspect t =
        t.amstRank <= k || Set.notMember t.amstThreadId knownThreadIds
      candidates = filter shouldInspect discovered
      skipped = filter (not . shouldInspect) discovered
   in (candidates, skipped)

-- | Navigate to the account's AI Mode entry URL (e.g. https://www.google.com/ai),
-- check for Google login redirects, scroll the history sidebar to lazy-load older
-- items, and return deduplicated sidebar thread entries in top-to-bottom order.
discoverAiModeSidebar ::
  CdpSession ->
  BrowserConfig ->
  Text ->
  IO (Either SyncError [AiModeSidebarThread])
discoverAiModeSidebar sess cfg entryUrl = do
  eiNav <- navigateAndSettle sess cfg entryUrl
  case eiNav of
    Left cdpErr -> pure (Left (SyncCdpError cdpErr))
    Right () -> do
      let discoverJs =
            T.unlines
              [ "(async () => {"
              , "  const sleep = ms => new Promise(r => setTimeout(r, ms));"
              , "  const href = String(window.location && window.location.href || '');"
              , "  const title = String(document.title || '');"
              , "  let authChallenge = null;"
              , "  if (href.includes('accounts.google.com/ServiceLogin') || href.includes('accounts.google.com/v3/signin') || href.includes('accounts.google.com/AccountChooser')) {"
              , "    authChallenge = 'google_login_redirect';"
              , "  } else if (title.includes('Just a moment') || document.querySelector('#challenge-running, iframe[src*=\"challenges.cloudflare.com\"]')) {"
              , "    authChallenge = 'bot_challenge';"
              , "  }"
              , "  if (authChallenge) {"
              , "    return JSON.stringify({ finalUrl: href, authChallenge, items: [] });"
              , "  }"
              , "  const nav = document.querySelector('nav, [role=\"navigation\"], aside');"
              , "  if (nav) {"
              , "    let prevHeight = -1;"
              , "    for (let i = 0; i < 12; i++) {"
              , "      nav.scrollTop = nav.scrollHeight;"
              , "      await sleep(250);"
              , "      if (nav.scrollHeight === prevHeight) break;"
              , "      prevHeight = nav.scrollHeight;"
              , "    }"
              , "  }"
              , "  const scope = nav || document;"
              , "  const anchors = Array.from(scope.querySelectorAll('a[href]'));"
              , "  const seen = new Set();"
              , "  const items = [];"
              , "  for (const a of anchors) {"
              , "    const u = String(a.href || '');"
              , "    if (!u || seen.has(u)) continue;"
              , "    const low = u.toLowerCase();"
              , "    if ((low.includes('/search?') && low.includes('udm=50')) || low.includes('/ai/thread/')) {"
              , "      seen.add(u);"
              , "      const label = String(a.innerText || a.getAttribute('aria-label') || a.title || '').trim();"
              , "      items.push({ url: u, title: label });"
              , "    }"
              , "  }"
              , "  return JSON.stringify({ finalUrl: href, authChallenge: null, items });"
              , "})()"
              ]
      eiJsonTxt <- evalJsText sess cfg.commandTimeoutMsBC discoverJs
      pure $ case eiJsonTxt of
        Left cdpErr -> Left (SyncCdpError cdpErr)
        Right jsonTxt ->
          case eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String SidebarProbeResponse of
            Left err -> Left (SyncDriverError GoogleAiMode ("Failed decoding AI Mode sidebar JSON: " <> T.pack err))
            Right resp -> case resp.sprAuthChallenge of
                Just reason | not (T.null (T.strip reason)) ->
                  Left (SyncAuthRequired GoogleAiMode (T.strip reason))
                _ ->
                  let toThread idx item =
                        let tid = deriveAiModeThreadId item.rsiUrl
                            ttl =
                              if T.null (T.strip item.rsiTitle)
                                then tid
                                else T.strip item.rsiTitle
                         in AiModeSidebarThread
                              { amstThreadId = tid
                              , amstUrl = item.rsiUrl
                              , amstTitle = ttl
                              , amstRank = idx
                              }
                      deduped =
                        nubBy
                          (\a b -> a.amstThreadId == b.amstThreadId)
                          (zipWith toThread [1 :: Int ..] resp.sprItems)
                   in Right deduped


-- | Capture an individual Google Search AI Mode thread using pre-navigation
-- network tapping (/async/folif, /async/folwr, udm=50) combined with a
-- post-hydration DOM snapshot of #rcnt / main.
captureAiModeThread ::
  CdpSession ->
  BrowserConfig ->
  Maybe Text ->
  Text ->
  AiModeSidebarThread ->
  IO (Either SyncError AiModeThreadCapture)
captureAiModeThread sess cfg mbWirePattern domSelector thread = do
  let urlPred = aiModeWireUrlPredicate mbWirePattern
      sel =
        if T.null (T.strip domSelector)
          then "#rcnt, main"
          else T.strip domSelector
      escapedSel = escapeJsSingleQuoted sel
      grabDomJs =
        T.unlines
          [ "(async () => {"
          , "  const sleep = ms => new Promise(r => setTimeout(r, ms));"
          , "  const href = String(window.location && window.location.href || '');"
          , "  if (href.includes('accounts.google.com/ServiceLogin') || href.includes('accounts.google.com/v3/signin')) {"
          , "    return JSON.stringify({ finalUrl: href, authChallenge: 'google_login_redirect', domHtml: '' });"
          , "  }"
          , "  const root0 = document.querySelector('" <> escapedSel <> "') || document.querySelector('#rcnt, main') || document.body;"
          , "  if (root0) {"
          , "    root0.querySelectorAll('button[aria-expanded=\"false\"]').forEach(b => {"
          , "      const lbl = String(b.getAttribute('aria-label') || b.innerText || '').toLowerCase();"
          , "      if (!lbl.includes('delete') && !lbl.includes('sign out') && !lbl.includes('menu')) {"
          , "        try { b.click(); } catch (_) {}"
          , "      }"
          , "    });"
          , "    await sleep(300);"
          , "  }"
          , "  const root = document.querySelector('" <> escapedSel <> "') || document.querySelector('#rcnt, main') || document.body;"
          , "  const domHtml = root ? String(root.outerHTML || '') : '';"
          , "  return JSON.stringify({ finalUrl: href, authChallenge: null, domHtml });"
          , "})()"
          ]

  eiTapped <-
    withNetworkTap sess cfg urlPred $ do
      eiNav <- navigateAndSettle sess cfg thread.amstUrl
      case eiNav of
        Left err -> pure (Left err)
        Right () -> evalJsText sess cfg.commandTimeoutMsBC grabDomJs

  now <- getCurrentTime
  let nowIso = T.pack (iso8601Show now)
  pure $ case eiTapped of
    Left cdpErr -> Left (SyncCdpError cdpErr)
    Right (jsonTxt, wireFrames) ->
      case eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String ThreadDomResponse of
        Left err ->
          Left (SyncDriverError GoogleAiMode ("Failed decoding AI Mode thread DOM JSON: " <> T.pack err))
        Right domResp ->
          case domResp.tdrAuthChallenge of
            Just reason | not (T.null (T.strip reason)) ->
              Left (SyncAuthRequired GoogleAiMode (T.strip reason))
            _ ->
              let wireCaptureFrames =
                    [ AiModeCaptureFrame
                        { amfSessionId = thread.amstThreadId
                        , amfTs = T.pack (iso8601Show wf.timestampWF)
                        , amfKind = "wire"
                        , amfUrl = Just wf.urlWF
                        , amfBody = Just wf.bodyWF
                        , amfStatus = Just wf.statusWF
                        , amfMimeType = Just wf.mimeTypeWF
                        , amfBase64Encoded = Just wf.base64EncodedWF
                        , amfError = Nothing
                        }
                    | wf <- wireFrames
                    ]
                  finalUrl =
                    if T.null (T.strip domResp.tdrFinalUrl)
                      then thread.amstUrl
                      else T.strip domResp.tdrFinalUrl
                  domFrames =
                    if T.null (T.strip domResp.tdrDomHtml)
                      then []
                      else
                        [ AiModeCaptureFrame
                            { amfSessionId = thread.amstThreadId
                            , amfTs = nowIso
                            , amfKind = "dom_snapshot"
                            , amfUrl = Just finalUrl
                            , amfBody = Just domResp.tdrDomHtml
                            , amfStatus = Just 200
                            , amfMimeType = Just "text/html"
                            , amfBase64Encoded = Just False
                            , amfError = Nothing
                            }
                        ]
                  allFrames = wireCaptureFrames <> domFrames
                  rawNdjson = serializeAiModeFramesNdjson allFrames
               in Right
                    AiModeThreadCapture
                      { amtcThread = thread
                      , amtcFinalUrl = finalUrl
                      , amtcFrames = allFrames
                      , amtcRawNdjson = rawNdjson
                      , amtcCapturedAt = now
                      }

escapeJsSingleQuoted :: Text -> Text
escapeJsSingleQuoted =
  T.replace "\n" " "
    . T.replace "\r" " "
    . T.replace "'" "\\'"
    . T.replace "\\" "\\\\"
