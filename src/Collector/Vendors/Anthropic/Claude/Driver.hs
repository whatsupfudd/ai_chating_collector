{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.Anthropic.Claude.Driver
  ( ClaudeDiscovery (..)
  , ClaudeThreadCapture (..)
  , ClaudeCaptureOutcome (..)
  , selectClaudeCandidates
  , discoverClaudeConversations
  , discoverClaudeConversationsWithOrg
  , captureClaudeThread
  , captureClaudeThreadWithOrg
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
import Collector.Vendors.Anthropic.Claude.Types
  ( ClaudeConversationWire
  , ClaudeListItem (..)
  , ClaudeOrg (..)
  , ClaudeThreadSummary (..)
  )
import Collector.Vendors.Anthropic.Claude.WireParser
  ( parseClaudeConversationBytes
  , parseClaudeListBytes
  , parseClaudeOrgsBytes
  , serializeClaudeRawJson
  )
import Data.Aeson (FromJSON (..), eitherDecodeStrict, withObject, (.:?))
import qualified Data.ByteString as BS
import Data.List (nubBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, getCurrentTime)
import GHC.Generics (Generic)

data ClaudeDiscovery = ClaudeDiscovery
  { cdOrgId :: Maybe Text
  , cdThreads :: [ClaudeThreadSummary]
  }
  deriving stock (Eq, Show)

data ClaudeThreadCapture = ClaudeThreadCapture
  { ctcSummary :: ClaudeThreadSummary
  , ctcWire :: ClaudeConversationWire
  , ctcRawJson :: BS.ByteString
  , ctcCapturedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data ClaudeCaptureOutcome
  = ClaudeCaptured ClaudeThreadCapture
  | ClaudeRateLimited (Maybe Int) Text
  | ClaudeCaptureError SyncError
  deriving stock (Eq, Show)

data ClaudeAuthPayload = ClaudeAuthPayload
  { capFinalUrl :: Text
  , capAuthChallenge :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ClaudeAuthPayload where
  parseJSON = withObject "ClaudeAuthPayload" $ \o ->
    ClaudeAuthPayload
      <$> (fromMaybe "" <$> (o .:? "finalUrl"))
      <*> (o .:? "authChallenge")

data InPageOrgResult = InPageOrgResult
  { iorAuthRequired :: Bool
  , iorRateLimited :: Bool
  , iorRetryAfterSec :: Maybe Int
  , iorHttpStatus :: Maybe Int
  , iorOrgId :: Maybe Text
  , iorError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON InPageOrgResult where
  parseJSON = withObject "InPageOrgResult" $ \o ->
    InPageOrgResult
      <$> (fromMaybe False <$> (o .:? "authRequired"))
      <*> (fromMaybe False <$> (o .:? "rateLimited"))
      <*> (o .:? "retryAfterSec")
      <*> (o .:? "httpStatus")
      <*> (o .:? "orgId")
      <*> (o .:? "error")

data InPageFetchResult = InPageFetchResult
  { ifrAuthRequired :: Bool
  , ifrRateLimited :: Bool
  , ifrRetryAfterSec :: Maybe Int
  , ifrHttpStatus :: Maybe Int
  , ifrBody :: Maybe Text
  , ifrError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON InPageFetchResult where
  parseJSON = withObject "InPageFetchResult" $ \o ->
    InPageFetchResult
      <$> (fromMaybe False <$> (o .:? "authRequired"))
      <*> (fromMaybe False <$> (o .:? "rateLimited"))
      <*> (o .:? "retryAfterSec")
      <*> (o .:? "httpStatus")
      <*> (o .:? "body")
      <*> (o .:? "error")

-- | Zero-navigation watermark selection for Anthropic Claude:
-- skip any already-stored thread whose ISO-8601 updated_at has not advanced
-- beyond chat.conversation.remote_updated_at.
selectClaudeCandidates ::
  Map Text (Maybe UTCTime) ->
  [ClaudeThreadSummary] ->
  ([ClaudeThreadSummary], [ClaudeThreadSummary])
selectClaudeCandidates knownWatermarks discovered =
  let shouldFetch :: ClaudeThreadSummary -> Bool
      shouldFetch s =
        case Map.lookup s.ctsThreadId knownWatermarks of
          Nothing -> True
          Just Nothing -> True
          Just (Just storedUpdatedAt) ->
            case s.ctsUpdatedAt of
              Nothing -> True
              Just remoteUpdatedAt -> remoteUpdatedAt > storedUpdatedAt
      candidates = filter shouldFetch discovered
      skipped = filter (not . shouldFetch) discovered
   in (candidates, skipped)

-- | Backwards-compatible wrapper returning only the discovered thread list.
discoverClaudeConversations ::
  CdpSession ->
  BrowserConfig ->
  Text ->
  IO (Either SyncError [ClaudeThreadSummary])
discoverClaudeConversations sess cfg entryUrl =
  fmap (.cdThreads) <$> discoverClaudeConversationsWithOrg sess cfg entryUrl

-- | Navigate to the Claude entry URL (e.g. https://claude.ai/new), verify auth,
-- resolve the active organization UUID once (via /api/organizations, cookie
-- lastActiveOrg, or /api/bootstrap), and actively fetch
-- /api/organizations/<orgId>/chat_conversations in-page with credentials.
-- Surfaces HTTP/parse errors explicitly instead of silently returning 0 items.
discoverClaudeConversationsWithOrg ::
  CdpSession ->
  BrowserConfig ->
  Text ->
  IO (Either SyncError ClaudeDiscovery)
discoverClaudeConversationsWithOrg sess cfg entryUrl = do
  let discoveryPred :: Text -> Bool
      discoveryPred u =
        "/api/organizations" `T.isInfixOf` u
      baseOrigin = extractOrigin entryUrl

  eiTapped <-
    withNetworkTap sess cfg discoveryPred $ do
      eiNav <- navigateAndSettle sess cfg entryUrl
      case eiNav of
        Left err -> pure (Left err)
        Right () -> checkClaudeAuth sess cfg.commandTimeoutMsBC

  case eiTapped of
    Left cdpErr -> pure (Left (SyncCdpError cdpErr))
    Right (authPayload, wireFrames) ->
      case authPayload.capAuthChallenge of
        Just reason | not (T.null (T.strip reason)) ->
          pure (Left (SyncAuthRequired AnthropicClaude (T.strip reason)))
        _ ->
          case [wf | wf <- wireFrames, wf.statusWF == 401 || wf.statusWF == 403] of
            (_ : _) ->
              pure (Left (SyncAuthRequired AnthropicClaude "claude_http_401_403"))
            [] -> do
              eiOrg <- resolveClaudeOrgInPage sess cfg.commandTimeoutMsBC
              case eiOrg of
                Left cdpErr ->
                  pure (Left (SyncCdpError cdpErr))
                Right orgRes
                  | orgRes.iorAuthRequired ->
                      pure (Left (SyncAuthRequired AnthropicClaude "claude_http_401_403"))
                  | orgRes.iorRateLimited ->
                      let waitNote = maybe "unknown" (\s -> T.pack (show s) <> "s") orgRes.iorRetryAfterSec
                       in pure
                            ( Left
                                ( SyncDriverError
                                    AnthropicClaude
                                    ("Rate limited (HTTP 429) resolving Claude organization (retry-after=" <> waitNote <> ")")
                                )
                            )
                  | otherwise -> do
                      let mbPassiveOrg = extractOrgFromWireFrames wireFrames
                          mbOrgId = firstJust orgRes.iorOrgId mbPassiveOrg
                      case mbOrgId of
                        Nothing ->
                          -- Fallback to passive wire frames if any were captured
                          case decodeListFromWireFrames baseOrigin Nothing wireFrames of
                            xs@(_ : _) -> pure (Right (ClaudeDiscovery Nothing xs))
                            [] ->
                              pure
                                ( Left
                                    ( SyncDriverError
                                        AnthropicClaude
                                        ( "Unable to resolve Claude organization UUID (status="
                                            <> T.pack (show orgRes.iorHttpStatus)
                                            <> ", err="
                                            <> fromMaybe "none" orgRes.iorError
                                            <> ")"
                                        )
                                    )
                                )
                        Just orgId -> do
                          eiList <- fetchClaudeListInPage sess cfg.commandTimeoutMsBC orgId
                          case eiList of
                            Left cdpErr ->
                              pure (Left (SyncCdpError cdpErr))
                            Right listRes
                              | listRes.ifrAuthRequired ->
                                  pure (Left (SyncAuthRequired AnthropicClaude "claude_http_401_403"))
                              | listRes.ifrRateLimited ->
                                  let waitNote = maybe "unknown" (\s -> T.pack (show s) <> "s") listRes.ifrRetryAfterSec
                                   in pure
                                        ( Left
                                            ( SyncDriverError
                                                AnthropicClaude
                                                ("Rate limited (HTTP 429) fetching Claude conversation list (retry-after=" <> waitNote <> ")")
                                            )
                                        )
                              | otherwise ->
                                  case listRes.ifrBody of
                                    Nothing ->
                                      pure
                                        ( Left
                                            ( SyncDriverError
                                                AnthropicClaude
                                                ( "Failed fetching /api/organizations/"
                                                    <> orgId
                                                    <> "/chat_conversations (status="
                                                    <> T.pack (show listRes.ifrHttpStatus)
                                                    <> ", err="
                                                    <> fromMaybe "none" listRes.ifrError
                                                    <> ")"
                                                )
                                            )
                                        )
                                    Just rawBody ->
                                      case parseClaudeListBytes (TE.encodeUtf8 rawBody) of
                                        Left parseErr ->
                                          pure
                                            ( Left
                                                ( SyncDriverError
                                                    AnthropicClaude
                                                    ( "Failed parsing Claude conversation list: "
                                                        <> parseErr
                                                        <> " (sample: "
                                                        <> T.take 160 rawBody
                                                        <> ")"
                                                    )
                                                )
                                            )
                                        Right items -> do
                                          let summaries = itemsToSummaries baseOrigin (Just orgId) items
                                          putStrLn $
                                            "@[Claude] discovered org="
                                              <> T.unpack orgId
                                              <> " conversations="
                                              <> show (length summaries)
                                          pure (Right (ClaudeDiscovery (Just orgId) summaries))

itemsToSummaries :: Text -> Maybe Text -> [ClaudeListItem] -> [ClaudeThreadSummary]
itemsToSummaries baseOrigin mbOrgId items =
  nubBy
    (\a b -> a.ctsThreadId == b.ctsThreadId)
    [ ClaudeThreadSummary
        { ctsThreadId = item.cliUuid
        , ctsOrgId = mbOrgId
        , ctsUrl = baseOrigin <> "/chat/" <> item.cliUuid
        , ctsTitle = item.cliName
        , ctsCreatedAt = item.cliCreatedAt
        , ctsUpdatedAt = item.cliUpdatedAt
        }
    | item <- items
    , not (T.null (T.strip item.cliUuid))
    ]

extractOrgFromWireFrames :: [CapturedWireFrame] -> Maybe Text
extractOrgFromWireFrames wireFrames =
  listToMaybe
    [ org.coUuid
    | wf <- wireFrames
    , wf.statusWF >= 200 && wf.statusWF < 300
    , not ("/chat_conversations" `T.isInfixOf` wf.urlWF)
    , Right orgs <- [parseClaudeOrgsBytes (TE.encodeUtf8 wf.bodyWF)]
    , org <- orgs
    ]

decodeListFromWireFrames :: Text -> Maybe Text -> [CapturedWireFrame] -> [ClaudeThreadSummary]
decodeListFromWireFrames baseOrigin mbOrgId wireFrames =
  let parsedItems =
        concat
          [ items
          | wf <- wireFrames
          , wf.statusWF >= 200 && wf.statusWF < 300
          , "/chat_conversations" `T.isInfixOf` wf.urlWF
          , not ("/chat_conversations/" `T.isInfixOf` wf.urlWF)
          , Right items <- [parseClaudeListBytes (TE.encodeUtf8 wf.bodyWF)]
          ]
   in itemsToSummaries baseOrigin mbOrgId parsedItems

resolveClaudeOrgInPage :: CdpSession -> Int -> IO (Either CdpError InPageOrgResult)
resolveClaudeOrgInPage sess timeoutMs = do
  let jsExpr =
        T.unlines
          [ "(async () => {"
          , "  try {"
          , "    const cookieMatch = String(document.cookie || '').match(/(?:^|;\\s*)lastActiveOrg=([^;]+)/);"
          , "    const cookieOrg = cookieMatch ? decodeURIComponent(cookieMatch[1]).trim() : null;"
          , "    const res = await fetch('/api/organizations', { credentials: 'include' });"
          , "    if (res.status === 401 || res.status === 403) {"
          , "      return JSON.stringify({ authRequired: true, rateLimited: false, retryAfterSec: null, httpStatus: res.status, orgId: null, error: null });"
          , "    }"
          , "    if (res.status === 429) {"
          , "      const ra = parseInt(res.headers.get('retry-after') || '', 10);"
          , "      const retryAfterSec = Number.isFinite(ra) && ra > 0 ? ra : null;"
          , "      return JSON.stringify({ authRequired: false, rateLimited: true, retryAfterSec, httpStatus: 429, orgId: null, error: 'http_429' });"
          , "    }"
          , "    if (res.ok) {"
          , "      const orgs = await res.json();"
          , "      if (Array.isArray(orgs) && orgs.length > 0) {"
          , "        const preferred = cookieOrg && orgs.find(o => o && o.uuid === cookieOrg);"
          , "        const chosen = preferred || orgs.find(o => o && Array.isArray(o.capabilities) && o.capabilities.includes('chat')) || orgs[0];"
          , "        const uid = chosen && typeof chosen.uuid === 'string' ? chosen.uuid.trim() : null;"
          , "        if (uid) {"
          , "          return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: res.status, orgId: uid, error: null });"
          , "        }"
          , "      }"
          , "    }"
          , "    if (cookieOrg && cookieOrg.length >= 8) {"
          , "      return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: res.status, orgId: cookieOrg, error: null });"
          , "    }"
          , "    const bRes = await fetch('/api/bootstrap', { credentials: 'include' });"
          , "    if (bRes.ok) {"
          , "      const bJson = await bRes.json();"
          , "      const memberships = bJson && bJson.account && bJson.account.memberships;"
          , "      if (Array.isArray(memberships) && memberships.length > 0) {"
          , "        const mOrg = memberships[0] && memberships[0].organization && memberships[0].organization.uuid;"
          , "        if (typeof mOrg === 'string' && mOrg.trim().length > 0) {"
          , "          return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: bRes.status, orgId: mOrg.trim(), error: null });"
          , "        }"
          , "      }"
          , "    }"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: res.status, orgId: null, error: 'no_org_found' });"
          , "  } catch (e) {"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: null, orgId: null, error: String(e) });"
          , "  }"
          , "})()"
          ]
  eiTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiTxt of
    Left err -> Left err
    Right jsonTxt ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String InPageOrgResult) of
        Left decErr -> Left (CdpUnexpectedPayload ("Failed decoding Claude org result: " <> T.pack decErr))
        Right res -> Right res

fetchClaudeListInPage :: CdpSession -> Int -> Text -> IO (Either CdpError InPageFetchResult)
fetchClaudeListInPage sess timeoutMs orgId = do
  let escapedOrg = escapeJsSingleQuoted orgId
      jsExpr =
        T.unlines
          [ "(async () => {"
          , "  try {"
          , "    const url = '/api/organizations/" <> escapedOrg <> "/chat_conversations';"
          , "    const res = await fetch(url, { credentials: 'include' });"
          , "    if (res.status === 401 || res.status === 403) {"
          , "      return JSON.stringify({ authRequired: true, rateLimited: false, retryAfterSec: null, httpStatus: res.status, body: null, error: null });"
          , "    }"
          , "    if (res.status === 429) {"
          , "      const ra = parseInt(res.headers.get('retry-after') || '', 10);"
          , "      const retryAfterSec = Number.isFinite(ra) && ra > 0 ? ra : null;"
          , "      return JSON.stringify({ authRequired: false, rateLimited: true, retryAfterSec, httpStatus: 429, body: null, error: 'http_429' });"
          , "    }"
          , "    if (!res.ok) {"
          , "      return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: res.status, body: null, error: 'http_' + res.status });"
          , "    }"
          , "    const body = await res.text();"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: res.status, body, error: null });"
          , "  } catch (e) {"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: null, body: null, error: String(e) });"
          , "  }"
          , "})()"
          ]
  eiTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiTxt of
    Left err -> Left err
    Right jsonTxt ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String InPageFetchResult) of
        Left decErr -> Left (CdpUnexpectedPayload ("Failed decoding Claude list result: " <> T.pack decErr))
        Right res -> Right res

-- | Backwards-compatible single-thread capture wrapper.
captureClaudeThread ::
  CdpSession ->
  BrowserConfig ->
  ClaudeThreadSummary ->
  IO (Either SyncError ClaudeThreadCapture)
captureClaudeThread sess cfg summary = do
  outcome <- captureClaudeThreadWithOrg sess cfg summary.ctsOrgId summary
  pure $ case outcome of
    ClaudeCaptured cap -> Right cap
    ClaudeRateLimited _ msg -> Left (SyncDriverError AnthropicClaude msg)
    ClaudeCaptureError err -> Left err

-- | Capture a Claude thread directly in-page using the cached organization UUID
-- (avoiding full-page SPA reloads per thread), returning an explicit
-- 'ClaudeRateLimited' outcome on HTTP 429. Falls back to tab navigation +
-- passive network tap if no orgId is available.
captureClaudeThreadWithOrg ::
  CdpSession ->
  BrowserConfig ->
  Maybe Text ->
  ClaudeThreadSummary ->
  IO ClaudeCaptureOutcome
captureClaudeThreadWithOrg sess cfg mbOrgId summary =
  case firstJust mbOrgId summary.ctsOrgId of
    Nothing -> do
      eiNav <- captureClaudeThreadViaNavigation sess cfg summary
      pure $ case eiNav of
        Left err -> ClaudeCaptureError err
        Right cap -> ClaudeCaptured cap
    Just orgId -> do
      eiFetch <- fetchClaudeThreadInPage sess cfg.commandTimeoutMsBC orgId summary.ctsThreadId
      now <- getCurrentTime
      pure $ case eiFetch of
        Left cdpErr -> ClaudeCaptureError (SyncCdpError cdpErr)
        Right res
          | res.ifrAuthRequired ->
              ClaudeCaptureError (SyncAuthRequired AnthropicClaude "claude_http_401_403")
          | res.ifrRateLimited ->
              ClaudeRateLimited
                res.ifrRetryAfterSec
                ( "HTTP 429 rate limited on /chat_conversations/"
                    <> summary.ctsThreadId
                    <> maybe "" (\s -> " (retry-after=" <> T.pack (show s) <> "s)") res.ifrRetryAfterSec
                )
          | otherwise ->
              case res.ifrBody of
                Nothing ->
                  ClaudeCaptureError
                    ( SyncDriverError
                        AnthropicClaude
                        ( "In-page fetch failed for /chat_conversations/"
                            <> summary.ctsThreadId
                            <> " (status="
                            <> T.pack (show res.ifrHttpStatus)
                            <> ", err="
                            <> fromMaybe "none" res.ifrError
                            <> ")"
                        )
                    )
                Just bodyTxt ->
                  let rawBytes = TE.encodeUtf8 bodyTxt
                   in case parseClaudeConversationBytes rawBytes of
                        Left parseErr ->
                          ClaudeCaptureError
                            ( SyncDriverError
                                AnthropicClaude
                                ("Failed parsing Claude thread " <> summary.ctsThreadId <> ": " <> parseErr)
                            )
                        Right wire ->
                          ClaudeCaptured
                            ClaudeThreadCapture
                              { ctcSummary = summary
                              , ctcWire = wire
                              , ctcRawJson = serializeClaudeRawJson rawBytes
                              , ctcCapturedAt = now
                              }

fetchClaudeThreadInPage ::
  CdpSession ->
  Int ->
  Text ->
  Text ->
  IO (Either CdpError InPageFetchResult)
fetchClaudeThreadInPage sess timeoutMs orgId threadId = do
  let escapedOrg = escapeJsSingleQuoted orgId
      escapedTid = escapeJsSingleQuoted threadId
      jsExpr =
        T.unlines
          [ "(async () => {"
          , "  try {"
          , "    const url = '/api/organizations/" <> escapedOrg <> "/chat_conversations/" <> escapedTid <> "?tree=True&rendering_mode=messages&render_all_tools=true';"
          , "    const res = await fetch(url, { credentials: 'include' });"
          , "    if (res.status === 401 || res.status === 403) {"
          , "      return JSON.stringify({ authRequired: true, rateLimited: false, retryAfterSec: null, httpStatus: res.status, body: null, error: null });"
          , "    }"
          , "    if (res.status === 429) {"
          , "      const ra = parseInt(res.headers.get('retry-after') || '', 10);"
          , "      const retryAfterSec = Number.isFinite(ra) && ra > 0 ? ra : null;"
          , "      return JSON.stringify({ authRequired: false, rateLimited: true, retryAfterSec, httpStatus: 429, body: null, error: 'http_429' });"
          , "    }"
          , "    if (!res.ok) {"
          , "      return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: res.status, body: null, error: 'http_' + res.status });"
          , "    }"
          , "    const body = await res.text();"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: res.status, body, error: null });"
          , "  } catch (e) {"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: null, body: null, error: String(e) });"
          , "  }"
          , "})()"
          ]
  eiTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiTxt of
    Left err -> Left err
    Right jsonTxt ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String InPageFetchResult) of
        Left decErr -> Left (CdpUnexpectedPayload ("Failed decoding Claude thread result: " <> T.pack decErr))
        Right res -> Right res

captureClaudeThreadViaNavigation ::
  CdpSession ->
  BrowserConfig ->
  ClaudeThreadSummary ->
  IO (Either SyncError ClaudeThreadCapture)
captureClaudeThreadViaNavigation sess cfg summary = do
  let threadUrlPred :: Text -> Bool
      threadUrlPred u =
        "/chat_conversations/" `T.isInfixOf` u
          && summary.ctsThreadId `T.isInfixOf` u

  eiTapped <-
    withNetworkTap sess cfg threadUrlPred $ do
      eiNav <- navigateAndSettle sess cfg summary.ctsUrl
      case eiNav of
        Left err -> pure (Left err)
        Right () -> checkClaudeAuth sess cfg.commandTimeoutMsBC

  now <- getCurrentTime
  case eiTapped of
    Left cdpErr -> pure (Left (SyncCdpError cdpErr))
    Right (authPayload, wireFrames) ->
      case authPayload.capAuthChallenge of
        Just reason | not (T.null (T.strip reason)) ->
          pure (Left (SyncAuthRequired AnthropicClaude (T.strip reason)))
        _ ->
          case [wf | wf <- wireFrames, wf.statusWF == 401 || wf.statusWF == 403] of
            (_ : _) ->
              pure (Left (SyncAuthRequired AnthropicClaude "claude_http_401_403"))
            [] -> do
              let okBodies = [TE.encodeUtf8 wf.bodyWF | wf <- wireFrames, wf.statusWF >= 200 && wf.statusWF < 300]
              case reverse okBodies of
                [] ->
                  pure
                    ( Left
                        ( SyncDriverError
                            AnthropicClaude
                            ("No /chat_conversations/" <> summary.ctsThreadId <> " JSON payload captured")
                        )
                    )
                (latestBody : _) ->
                  case parseClaudeConversationBytes latestBody of
                    Left parseErr ->
                      pure
                        ( Left
                            ( SyncDriverError
                                AnthropicClaude
                                ("Failed parsing Claude thread " <> summary.ctsThreadId <> ": " <> parseErr)
                            )
                        )
                    Right wire ->
                      pure $
                        Right
                          ClaudeThreadCapture
                            { ctcSummary = summary
                            , ctcWire = wire
                            , ctcRawJson = serializeClaudeRawJson latestBody
                            , ctcCapturedAt = now
                            }

checkClaudeAuth :: CdpSession -> Int -> IO (Either CdpError ClaudeAuthPayload)
checkClaudeAuth sess timeoutMs = do
  let jsExpr =
        T.unlines
          [ "(() => {"
          , "  const href = String(window.location && window.location.href || '');"
          , "  const title = String(document.title || '');"
          , "  let authChallenge = null;"
          , "  if (title.includes('Just a moment') || document.querySelector('#challenge-running, iframe[src*=\"challenges.cloudflare.com\"]')) {"
          , "    authChallenge = 'cloudflare_turnstile_challenge';"
          , "  } else if (href.includes('/login') || href.includes('/auth/')) {"
          , "    authChallenge = 'claude_login_redirect';"
          , "  }"
          , "  return JSON.stringify({ finalUrl: href, authChallenge });"
          , "})()"
          ]
  eiTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiTxt of
    Left err -> Left err
    Right jsonTxt ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String ClaudeAuthPayload) of
        Left decErr -> Left (CdpUnexpectedPayload ("Failed decoding Claude auth probe: " <> T.pack decErr))
        Right payload -> Right payload

extractOrigin :: Text -> Text
extractOrigin rawUrl =
  let (schemePart, afterScheme) = T.breakOn "://" (T.strip rawUrl)
   in case T.stripPrefix "://" afterScheme of
        Nothing -> T.dropWhileEnd (== '/') (T.strip rawUrl)
        Just rest ->
          let authority = T.takeWhile (/= '/') rest
           in schemePart <> "://" <> authority

escapeJsSingleQuoted :: Text -> Text
escapeJsSingleQuoted =
  T.replace "\n" " "
    . T.replace "\r" " "
    . T.replace "'" "\\'"
    . T.replace "\\" "\\\\"

firstJust :: Maybe a -> Maybe a -> Maybe a
firstJust (Just x) _ = Just x
firstJust Nothing y = y
