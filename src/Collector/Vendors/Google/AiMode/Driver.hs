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

aiModeClickPrefix :: Text
aiModeClickPrefix = "aimode-click://"

data AiModeThreadCapture = AiModeThreadCapture
  { amtcThread :: AiModeSidebarThread
  , amtcFinalUrl :: Text
  , amtcFrames :: [AiModeCaptureFrame]
  , amtcRawNdjson :: BS.ByteString
  , amtcCapturedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data RawSidebarItem = RawSidebarItem
  { rsiThreadId :: Maybe Text
  , rsiUrl :: Text
  , rsiTitle :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON RawSidebarItem where
  parseJSON = withObject "RawSidebarItem" $ \o ->
    RawSidebarItem
      <$> (o .:? "threadId")
      <*> o .: "url"
      <*> (fromMaybe "" <$> (o .:? "title"))

data SidebarProbeResponse = SidebarProbeResponse
  { sprFinalUrl :: Text
  , sprAuthChallenge :: Maybe Text
  , sprSetSize :: Maybe Int
  , sprItems :: [RawSidebarItem]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON SidebarProbeResponse where
  parseJSON = withObject "SidebarProbeResponse" $ \o ->
    SidebarProbeResponse
      <$> (fromMaybe "" <$> (o .:? "finalUrl"))
      <*> (o .:? "authChallenge")
      <*> (o .:? "setSize")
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
-- locate the "AI Mode history" navigation sidebar (opening it if collapsed),
-- scroll the real overflow-y scrollable container step-by-step while
-- accumulating all virtualized/lazy-loaded thread buttons (using
-- data-xid="threads-list-root" and aria-setsize when present), and return
-- deduplicated conversation threads in top-to-bottom order.
-- Retains the <a href> fallback for local fixture pages.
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
              , "    return JSON.stringify({ finalUrl: href, authChallenge, setSize: null, items: [] });"
              , "  }"
              , "  const findHistoryNav = () =>"
              , "    document.querySelector('[role=\"navigation\"][aria-label*=\"AI Mode history\" i]')"
              , "    || document.querySelector('nav[aria-label*=\"AI Mode history\" i]');"
              , "  const findListRoot = (h) =>"
              , "    (h && h.querySelector('[data-xid=\"threads-list-root\"]'))"
              , "    || document.querySelector('[data-xid=\"threads-list-root\"]');"
              , "  let hist = findHistoryNav();"
              , "  const getThreadBtns = () => {"
              , "    const listRoot = findListRoot(hist);"
              , "    const scope = listRoot || hist || document;"
              , "    const scoped = Array.from(scope.querySelectorAll('button[data-thread-id]'));"
              , "    const all = scoped.length > 0 ? scoped : Array.from(document.querySelectorAll('button[data-thread-id]'));"
              , "    return all.filter(b => !b.hasAttribute('data-journey-id'));"
              , "  };"
              , "  if (getThreadBtns().length === 0) {"
              , "    const openBtn = document.querySelector('button[aria-label*=\"Open sidebar\" i]');"
              , "    if (openBtn) {"
              , "      try { openBtn.click(); } catch (_) {}"
              , "    }"
              , "    for (let i = 0; i < 12; i++) {"
              , "      await sleep(250);"
              , "      hist = findHistoryNav();"
              , "      if (getThreadBtns().length > 0) break;"
              , "    }"
              , "  }"
              , "  const findRealScrollContainer = (startEl) => {"
              , "    let cur = startEl;"
              , "    while (cur && cur !== document.documentElement) {"
              , "      const st = getComputedStyle(cur);"
              , "      if (/auto|scroll|overlay/i.test(st.overflowY) && cur.scrollHeight > cur.clientHeight + 4) {"
              , "        return cur;"
              , "      }"
              , "      cur = cur.parentElement;"
              , "    }"
              , "    if (hist) {"
              , "      const candidates = Array.from(hist.querySelectorAll('*')).filter(el => {"
              , "        const st = getComputedStyle(el);"
              , "        return /auto|scroll|overlay/i.test(st.overflowY) && el.scrollHeight > el.clientHeight + 4;"
              , "      });"
              , "      if (candidates.length > 0) {"
              , "        candidates.sort((a, b) => b.scrollHeight - a.scrollHeight);"
              , "        return candidates[0];"
              , "      }"
              , "    }"
              , "    return hist;"
              , "  };"
              , "  const collected = new Map();"
              , "  let seqCounter = 0;"
              , "  let setSize = null;"
              , "  const harvestVisible = () => {"
              , "    const btns = getThreadBtns();"
              , "    for (const btn of btns) {"
              , "      const tid = String(btn.getAttribute('data-thread-id') || '').trim();"
              , "      if (!tid) continue;"
              , "      const li = btn.closest('[role=\"listitem\"]');"
              , "      if (li) {"
              , "        const ss = parseInt(li.getAttribute('aria-setsize') || '', 10);"
              , "        if (Number.isFinite(ss) && ss > 0 && (setSize === null || ss > setSize)) setSize = ss;"
              , "      }"
              , "      if (collected.has(tid)) continue;"
              , "      const posAttr = li ? parseInt(li.getAttribute('aria-posinset') || '', 10) : NaN;"
              , "      const rawAria = String(btn.getAttribute('aria-label') || '');"
              , "      const ariaPosMatch = rawAria.match(/,\\s*(\\d+)\\s+of\\s+(\\d+)\\s*$/i);"
              , "      if (ariaPosMatch) {"
              , "        const ss2 = parseInt(ariaPosMatch[2], 10);"
              , "        if (Number.isFinite(ss2) && ss2 > 0 && (setSize === null || ss2 > setSize)) setSize = ss2;"
              , "      }"
              , "      const pos = Number.isFinite(posAttr) ? posAttr : (ariaPosMatch ? parseInt(ariaPosMatch[1], 10) : (1000000 + seqCounter));"
              , "      seqCounter += 1;"
              , "      const cleanAria = rawAria.replace(/,\\s*\\d+\\s+of\\s+\\d+\\s*$/i, '').trim();"
              , "      const rawText = String(btn.innerText || '').replace(/\\s+/g, ' ').trim();"
              , "      const bestTitle = (cleanAria.length >= rawText.length ? cleanAria : rawText).slice(0, 200);"
              , "      collected.set(tid, { pos, threadId: tid, url: 'aimode-click://' + tid, title: bestTitle });"
              , "    }"
              , "    return btns;"
              , "  };"
              , "  harvestVisible();"
              , "  let prevCollected = collected.size;"
              , "  let idleRounds = 0;"
              , "  for (let round = 0; round < 160; round++) {"
              , "    if (setSize !== null && collected.size >= setSize) break;"
              , "    const btnsNow = harvestVisible();"
              , "    if (btnsNow.length === 0) break;"
              , "    const listRoot = findListRoot(hist);"
              , "    const lastBtn = btnsNow[btnsNow.length - 1];"
              , "    const scroller = findRealScrollContainer(listRoot || lastBtn.parentElement);"
              , "    const prevTop = scroller ? scroller.scrollTop : 0;"
              , "    const sentinel = listRoot ? listRoot.lastElementChild : null;"
              , "    if (sentinel && !sentinel.matches('[role=\"listitem\"]')) {"
              , "      try { sentinel.scrollIntoView({ block: 'end' }); } catch (_) {}"
              , "    } else {"
              , "      try { lastBtn.scrollIntoView({ block: 'end' }); } catch (_) {}"
              , "    }"
              , "    if (scroller) {"
              , "      const step = Math.max(320, Math.floor(scroller.clientHeight * 0.85));"
              , "      const maxTop = Math.max(0, scroller.scrollHeight - scroller.clientHeight);"
              , "      const nextTop = Math.min(maxTop, Math.max(scroller.scrollTop, prevTop) + step);"
              , "      scroller.scrollTop = nextTop;"
              , "      try { scroller.dispatchEvent(new Event('scroll', { bubbles: true })); } catch (_) {}"
              , "    }"
              , "    await sleep(300);"
              , "    harvestVisible();"
              , "    const moved = scroller ? (Math.abs(scroller.scrollTop - prevTop) > 2) : false;"
              , "    if (collected.size > prevCollected) {"
              , "      prevCollected = collected.size;"
              , "      idleRounds = 0;"
              , "    } else if (moved) {"
              , "      idleRounds = Math.max(0, idleRounds - 1);"
              , "    } else {"
              , "      idleRounds += 1;"
              , "      if (idleRounds >= 8) break;"
              , "    }"
              , "  }"
              , "  const items = Array.from(collected.values())"
              , "    .sort((a, b) => a.pos - b.pos)"
              , "    .map(({ threadId, url, title }) => ({ threadId, url, title }));"
              , "  if (items.length === 0) {"
              , "    const seen = new Set();"
              , "    const navFallback = hist || document.querySelector('nav, [role=\"navigation\"], aside') || document;"
              , "    const anchors = Array.from(navFallback.querySelectorAll('a[href]'));"
              , "    for (const a of anchors) {"
              , "      const u = String(a.href || '');"
              , "      if (!u || u.endsWith('#') || seen.has(u)) continue;"
              , "      const low = u.toLowerCase();"
              , "      if ((low.includes('/search?') && low.includes('udm=50')) || low.includes('/ai/thread/')) {"
              , "        seen.add(u);"
              , "        const label = String(a.innerText || a.getAttribute('aria-label') || a.title || '').trim();"
              , "        items.push({ threadId: null, url: u, title: label });"
              , "      }"
              , "    }"
              , "  }"
              , "  return JSON.stringify({ finalUrl: href, authChallenge: null, setSize, items });"
              , "})()"
              ]
      eiJsonTxt <- evalJsText sess (max 180000 cfg.commandTimeoutMsBC) discoverJs
      case eiJsonTxt of
        Left cdpErr -> pure (Left (SyncCdpError cdpErr))
        Right jsonTxt ->
          case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String SidebarProbeResponse) of
            Left err ->
              pure (Left (SyncDriverError GoogleAiMode ("Failed decoding AI Mode sidebar JSON: " <> T.pack err)))
            Right resp ->
              case resp.sprAuthChallenge of
                Just reason | not (T.null (T.strip reason)) ->
                  pure (Left (SyncAuthRequired GoogleAiMode (T.strip reason)))
                _ ->
                  let toThread idx item =
                        let tid =
                              case item.rsiThreadId of
                                Just rawTid | not (T.null (T.strip rawTid)) -> T.strip rawTid
                                _ -> deriveAiModeThreadId item.rsiUrl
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
                   in do
                        putStrLn $
                          "@[AiMode] discovered "
                            <> show (length deduped)
                            <> " sidebar thread(s)"
                            <> maybe "" (\n -> " (aria-setsize=" <> show n <> ")") resp.sprSetSize
                        pure (Right deduped)

-- | Capture an individual Google Search AI Mode thread using pre-navigation /
-- pre-click network tapping (/async/folif, /async/folwr, udm=50) combined with
-- a post-hydration DOM snapshot of #rcnt / main.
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
      waitBudgetMs = max 8000 cfg.navigationWaitMsBC

  eiTapped <-
    case T.stripPrefix aiModeClickPrefix thread.amstUrl of
      Just rawThreadId ->
        withNetworkTap sess cfg urlPred $
          evalJsText sess (max 45000 cfg.commandTimeoutMsBC) (buildClickAndGrabJs rawThreadId escapedSel waitBudgetMs)
      Nothing ->
        withNetworkTap sess cfg urlPred $ do
          eiNav <- navigateAndSettle sess cfg thread.amstUrl
          case eiNav of
            Left err -> pure (Left err)
            Right () -> evalJsText sess cfg.commandTimeoutMsBC (buildGrabDomJs escapedSel)

  now <- getCurrentTime
  let nowIso = T.pack (iso8601Show now)
  pure $ case eiTapped of
    Left cdpErr -> Left (SyncCdpError cdpErr)
    Right (jsonTxt, wireFrames) ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String ThreadDomResponse) of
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

buildClickAndGrabJs :: Text -> Text -> Int -> Text
buildClickAndGrabJs rawThreadId escapedSel waitBudgetMs =
  let escapedTid = escapeJsSingleQuoted rawThreadId
      maxPolls = max 10 (waitBudgetMs `div` 250)
   in T.unlines
        [ "(async () => {"
        , "  const sleep = ms => new Promise(r => setTimeout(r, ms));"
        , "  const tid = '" <> escapedTid <> "';"
        , "  const findBtn = () => document.querySelector('button[data-thread-id=\"' + tid + '\"]');"
        , "  let btn = findBtn();"
        , "  if (!btn) {"
        , "    const openBtn = document.querySelector('button[aria-label*=\"Open sidebar\" i]');"
        , "    if (openBtn) { try { openBtn.click(); } catch (_) {} }"
        , "    for (let i = 0; i < 8 && !btn; i++) { await sleep(250); btn = findBtn(); }"
        , "  }"
        , "  if (!btn) {"
        , "    const listRoot = document.querySelector('[data-xid=\"threads-list-root\"]');"
        , "    let scroller = null;"
        , "    for (let cur = listRoot; cur && cur !== document.documentElement; cur = cur.parentElement) {"
        , "      const st = getComputedStyle(cur);"
        , "      if (/auto|scroll|overlay/i.test(st.overflowY) && cur.scrollHeight > cur.clientHeight + 4) { scroller = cur; break; }"
        , "    }"
        , "    if (scroller) {"
        , "      const step = Math.max(320, Math.floor(scroller.clientHeight * 0.85));"
        , "      scroller.scrollTop = 0;"
        , "      await sleep(150);"
        , "      for (let i = 0; i < 80 && !btn; i++) {"
        , "        btn = findBtn();"
        , "        if (btn) break;"
        , "        const prev = scroller.scrollTop;"
        , "        scroller.scrollTop = Math.min(scroller.scrollHeight, prev + step);"
        , "        try { scroller.dispatchEvent(new Event('scroll', { bubbles: true })); } catch (_) {}"
        , "        await sleep(200);"
        , "        if (Math.abs(scroller.scrollTop - prev) <= 2) break;"
        , "      }"
        , "    }"
        , "  }"
        , "  const prevSig = (() => {"
        , "    const r = document.querySelector('#rcnt, main');"
        , "    return r ? String(r.innerText || '').slice(0, 200) : '';"
        , "  })();"
        , "  if (btn) {"
        , "    btn.scrollIntoView({ block: 'nearest' });"
        , "    btn.click();"
        , "  }"
        , "  for (let i = 0; i < " <> T.pack (show maxPolls) <> "; i++) {"
        , "    await sleep(250);"
        , "    const hrefNow = String(window.location && window.location.href || '');"
        , "    const rNow = document.querySelector('#rcnt, main');"
        , "    const hasTurns = rNow && Boolean(rNow.querySelector('[data-scope-id=\"turn\"], [data-subtree=\"aimc\"], .Zkbeff'));"
        , "    const sigNow = rNow ? String(rNow.innerText || '').slice(0, 200) : '';"
        , "    if (hrefNow.includes(tid) && hasTurns && (sigNow !== prevSig || i >= 4)) {"
        , "      break;"
        , "    }"
        , "  }"
        , "  await sleep(700);"
        , "  const href = String(window.location && window.location.href || '');"
        , "  if (href.includes('accounts.google.com/ServiceLogin') || href.includes('accounts.google.com/v3/signin')) {"
        , "    return JSON.stringify({ finalUrl: href, authChallenge: 'google_login_redirect', domHtml: '' });"
        , "  }"
        , "  const root0 = document.querySelector('" <> escapedSel <> "') || document.querySelector('#rcnt, main') || document.body;"
        , "  if (root0) {"
        , "    root0.querySelectorAll('button[aria-expanded=\"false\"]').forEach(b => {"
        , "      const lbl = String(b.getAttribute('aria-label') || b.innerText || '').toLowerCase();"
        , "      if (!lbl.includes('delete') && !lbl.includes('sign out') && !lbl.includes('menu') && !lbl.includes('sidebar')) {"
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

buildGrabDomJs :: Text -> Text
buildGrabDomJs escapedSel =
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

escapeJsSingleQuoted :: Text -> Text
escapeJsSingleQuoted =
  T.replace "\n" " "
    . T.replace "\r" " "
    . T.replace "'" "\\'"
    . T.replace "\\" "\\\\"
