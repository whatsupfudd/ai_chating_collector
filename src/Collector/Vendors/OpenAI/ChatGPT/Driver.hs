{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.OpenAI.ChatGPT.Driver
  ( OpenAiDiscovery (..)
  , OpenAiThreadCapture (..)
  , OpenAiCaptureOutcome (..)
  , selectOpenAiCandidates
  , discoverOpenAiConversations
  , discoverOpenAiConversationsWithSession
  , captureOpenAiThread
  , captureOpenAiThreadWithToken
  ) where

import Collector.Core.Config (BrowserConfig (..))
import Collector.Core.Types
  ( CapturedWireFrame (..)
  , CdpError (..)
  , SyncError (..)
  , VendorId (..)
  , renderCdpError
  )
import Collector.Infra.Browser.CdpClient (CdpSession, evalJsText)
import Collector.Infra.Browser.TabSession (navigateAndSettle, withNetworkTap)
import Collector.Vendors.OpenAI.ChatGPT.Types
  ( OaiConversationWire (..)
  , OaiListItem (..)
  , OaiListResponse (..)
  , OaiPageInfo (..)
  , OaiThreadSummary (..)
  )
import Collector.Vendors.OpenAI.ChatGPT.WireParser
  ( parseOaiListBytes
  , parseOaiPagesBytes
  , serializeOaiRawPages
  )
import Control.Concurrent (threadDelay)
import Data.Aeson (FromJSON (..), eitherDecodeStrict, withObject, (.:?))
import qualified Data.ByteString as BS
import Data.List (nubBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, getCurrentTime)
import GHC.Generics (Generic)

data OpenAiDiscovery = OpenAiDiscovery
  { oadAccessToken :: Maybe Text
  , oadThreads :: [OaiThreadSummary]
  , oadRateLimited :: Bool
  }
  deriving stock (Eq, Show)

data OpenAiThreadCapture = OpenAiThreadCapture
  { oatcSummary :: OaiThreadSummary
  , oatcWire :: OaiConversationWire
  , oatcRawJson :: BS.ByteString
  , oatcCapturedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data OpenAiCaptureOutcome
  = OaiCaptured OpenAiThreadCapture
  | OaiRateLimited (Maybe Int) Text
  | OaiCaptureError SyncError
  deriving stock (Eq, Show)

data AuthCheckPayload = AuthCheckPayload
  { acpFinalUrl :: Text
  , acpAuthChallenge :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON AuthCheckPayload where
  parseJSON = withObject "AuthCheckPayload" $ \o ->
    AuthCheckPayload
      <$> (fromMaybe "" <$> (o .:? "finalUrl"))
      <*> (o .:? "authChallenge")

data InPageSessionResult = InPageSessionResult
  { ipsrHasEndpoint :: Bool
  , ipsrAuthRequired :: Bool
  , ipsrHttpStatus :: Maybe Int
  , ipsrAccessToken :: Maybe Text
  , ipsrError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON InPageSessionResult where
  parseJSON = withObject "InPageSessionResult" $ \o ->
    InPageSessionResult
      <$> (fromMaybe False <$> (o .:? "hasEndpoint"))
      <*> (fromMaybe False <$> (o .:? "authRequired"))
      <*> (o .:? "httpStatus")
      <*> (o .:? "accessToken")
      <*> (o .:? "error")

data InPagePageResult = InPagePageResult
  { ipprAuthRequired :: Bool
  , ipprRateLimited :: Bool
  , ipprRetryAfterSec :: Maybe Int
  , ipprHttpStatus :: Maybe Int
  , ipprBody :: Maybe Text
  , ipprError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON InPagePageResult where
  parseJSON = withObject "InPagePageResult" $ \o ->
    InPagePageResult
      <$> (fromMaybe False <$> (o .:? "authRequired"))
      <*> (fromMaybe False <$> (o .:? "rateLimited"))
      <*> (o .:? "retryAfterSec")
      <*> (o .:? "httpStatus")
      <*> (o .:? "body")
      <*> (o .:? "error")

-- | Zero-navigation watermark selection for OpenAI ChatGPT:
-- skip any already-stored thread whose remote update_time has not advanced
-- beyond chat.conversation.remote_updated_at.
selectOpenAiCandidates ::
  Map Text (Maybe UTCTime) ->
  [OaiThreadSummary] ->
  ([OaiThreadSummary], [OaiThreadSummary])
selectOpenAiCandidates knownWatermarks discovered =
  let shouldFetch :: OaiThreadSummary -> Bool
      shouldFetch s =
        case Map.lookup s.otsThreadId knownWatermarks of
          Nothing -> True -- Brand-new conversation
          Just Nothing -> True -- Previously stored without remote watermark
          Just (Just storedUpdatedAt) ->
            case s.otsUpdateTime of
              Nothing -> True -- Remote list omitted update_time; inspect conservatively
              Just remoteUpdatedAt -> remoteUpdatedAt > storedUpdatedAt
      candidates = filter shouldFetch discovered
      skipped = filter (not . shouldFetch) discovered
   in (candidates, skipped)

-- | Backwards-compatible wrapper returning only the discovered thread list.
discoverOpenAiConversations ::
  CdpSession ->
  BrowserConfig ->
  Text ->
  IO (Either SyncError [OaiThreadSummary])
discoverOpenAiConversations sess cfg entryUrl =
  fmap (.oadThreads) <$> discoverOpenAiConversationsWithSession sess cfg entryUrl

-- | Navigate to the OpenAI account entry URL (e.g. https://chatgpt.com), fetch
-- /api/auth/session ONCE, paginate /backend-api/conversations (limit=100), and
-- return both the reusable Bearer token and discovered thread summaries.
-- Falls back to passive CDP wire frames only when /api/auth/session returns 404
-- (e.g. local FixtureServer).
discoverOpenAiConversationsWithSession ::
  CdpSession ->
  BrowserConfig ->
  Text ->
  IO (Either SyncError OpenAiDiscovery)
discoverOpenAiConversationsWithSession sess cfg entryUrl = do
  let listUrlPred :: Text -> Bool
      listUrlPred u =
        "/backend-api/conversations" `T.isInfixOf` u
          && not ("/backend-api/conversation/" `T.isInfixOf` u)
      baseOrigin = extractOrigin entryUrl

  eiTapped <-
    withNetworkTap sess cfg listUrlPred $ do
      eiNav <- navigateAndSettle sess cfg entryUrl
      case eiNav of
        Left err -> pure (Left err)
        Right () -> checkOpenAiAuth sess cfg.commandTimeoutMsBC

  case eiTapped of
    Left cdpErr -> pure (Left (SyncCdpError cdpErr))
    Right (authPayload, wireFrames) ->
      case authPayload.acpAuthChallenge of
        Just reason | not (T.null (T.strip reason)) ->
          pure (Left (SyncAuthRequired OpenAiChatGpt (T.strip reason)))
        _ ->
          case [wf | wf <- wireFrames, wf.statusWF == 401 || wf.statusWF == 403] of
            (_ : _) ->
              pure (Left (SyncAuthRequired OpenAiChatGpt "openai_http_401_403"))
            [] -> do
              eiSess <- fetchOpenAiSessionInPage sess cfg.commandTimeoutMsBC
              case eiSess of
                Left cdpErr ->
                  pure (Left (SyncCdpError cdpErr))
                Right sessRes
                  | sessRes.ipsrAuthRequired ->
                      pure (Left (SyncAuthRequired OpenAiChatGpt "openai_session_auth_required"))
                  | not sessRes.ipsrHasEndpoint -> do
                      let validBodies = [TE.encodeUtf8 wf.bodyWF | wf <- wireFrames, wf.statusWF >= 200 && wf.statusWF < 300]
                      pure $
                        fmap
                          (\ts -> OpenAiDiscovery Nothing ts False)
                          (decodeListBodiesStrict baseOrigin validBodies)
                  | otherwise ->
                      case sessRes.ipsrAccessToken of
                        Nothing ->
                          pure
                            ( Left
                                ( SyncAuthRequired
                                    OpenAiChatGpt
                                    ("openai_missing_access_token: " <> fromMaybe "none" sessRes.ipsrError)
                                )
                            )
                        Just token ->
                          paginateOpenAiConversations sess cfg baseOrigin token

paginateOpenAiConversations ::
  CdpSession ->
  BrowserConfig ->
  Text ->
  Text ->
  IO (Either SyncError OpenAiDiscovery)
paginateOpenAiConversations sess cfg baseOrigin token =
  go 0 0 []
  where
    pageLimit :: Int
    pageLimit = 100

    maxPages :: Int
    maxPages = 50

    go :: Int -> Int -> [OaiListItem] -> IO (Either SyncError OpenAiDiscovery)
    go pageIdx offset acc
      | pageIdx >= maxPages =
          pure (Right (OpenAiDiscovery (Just token) (itemsToSummaries baseOrigin (reverse acc)) False))
      | otherwise = do
          eiPage <- fetchOpenAiListPageInPage sess cfg.commandTimeoutMsBC token offset pageLimit
          case eiPage of
            Left cdpErr ->
              if null acc
                then pure (Left (SyncCdpError cdpErr))
                else do
                  putStrLn $
                    "@[OpenAI] pagination stopped on page "
                      <> show (pageIdx + 1)
                      <> " ("
                      <> T.unpack (renderCdpError cdpErr)
                      <> "); proceeding with "
                      <> show (length acc)
                      <> " discovered conversation(s)."
                  pure (Right (OpenAiDiscovery (Just token) (itemsToSummaries baseOrigin (reverse acc)) False))
            Right pageRes
              | pageRes.ipprAuthRequired ->
                  pure (Left (SyncAuthRequired OpenAiChatGpt "openai_http_401_403"))
              | pageRes.ipprRateLimited -> do
                  let waitNote = maybe "unknown" (\s -> show s <> "s") pageRes.ipprRetryAfterSec
                  putStrLn $
                    "@[OpenAI] HTTP 429 during conversation list page "
                      <> show (pageIdx + 1)
                      <> " (retry-after="
                      <> waitNote
                      <> "); proceeding with "
                      <> show (length acc)
                      <> " discovered conversation(s)."
                  if null acc
                    then
                      pure
                        ( Left
                            ( SyncDriverError
                                OpenAiChatGpt
                                ("Rate limited (HTTP 429) on conversation list discovery (retry-after=" <> T.pack waitNote <> ")")
                            )
                        )
                    else
                      pure (Right (OpenAiDiscovery (Just token) (itemsToSummaries baseOrigin (reverse acc)) True))
              | otherwise ->
                  case pageRes.ipprBody of
                    Nothing ->
                      let errMsg =
                            "OpenAI list page "
                              <> T.pack (show (pageIdx + 1))
                              <> " failed (status="
                              <> T.pack (show pageRes.ipprHttpStatus)
                              <> ", err="
                              <> fromMaybe "none" pageRes.ipprError
                              <> ")"
                       in if null acc
                            then pure (Left (SyncDriverError OpenAiChatGpt errMsg))
                            else do
                              putStrLn $ "@[OpenAI] " <> T.unpack errMsg <> "; using partial list."
                              pure (Right (OpenAiDiscovery (Just token) (itemsToSummaries baseOrigin (reverse acc)) False))
                    Just rawBody ->
                      case parseOaiListBytes (TE.encodeUtf8 rawBody) of
                        Left parseErr ->
                          pure
                            ( Left
                                ( SyncDriverError
                                    OpenAiChatGpt
                                    ( "Failed parsing /backend-api/conversations page "
                                        <> T.pack (show (pageIdx + 1))
                                        <> ": "
                                        <> parseErr
                                        <> " (sample: "
                                        <> T.take 160 rawBody
                                        <> ")"
                                    )
                                )
                            )
                        Right listResp -> do
                          let pageItems = listResp.olrItems
                              nextAcc = reverse pageItems <> acc
                              nextOffset = offset + length pageItems
                              reachedTotal =
                                case listResp.olrTotal of
                                  Just tot -> nextOffset >= tot
                                  Nothing -> False
                          putStrLn $
                            "@[OpenAI] discovered page "
                              <> show (pageIdx + 1)
                              <> ": +"
                              <> show (length pageItems)
                              <> " items (accumulated="
                              <> show nextOffset
                              <> maybe "" (\t -> "/" <> show t) listResp.olrTotal
                              <> ")"
                          if null pageItems || length pageItems < pageLimit || reachedTotal
                            then pure (Right (OpenAiDiscovery (Just token) (itemsToSummaries baseOrigin (reverse nextAcc)) False))
                            else do
                              threadDelay 250000
                              go (pageIdx + 1) nextOffset nextAcc

itemsToSummaries :: Text -> [OaiListItem] -> [OaiThreadSummary]
itemsToSummaries baseOrigin items =
  nubBy
    (\a b -> a.otsThreadId == b.otsThreadId)
    [ OaiThreadSummary
        { otsThreadId = item.oliId
        , otsUrl = baseOrigin <> "/c/" <> item.oliId
        , otsTitle = item.oliTitle
        , otsCreateTime = item.oliCreateTime
        , otsUpdateTime = item.oliUpdateTime
        }
    | item <- items
    , not (T.null (T.strip item.oliId))
    ]

decodeListBodiesStrict :: Text -> [BS.ByteString] -> Either SyncError [OaiThreadSummary]
decodeListBodiesStrict baseOrigin rawBodies =
  case traverse parseOaiListBytes rawBodies of
    Left err -> Left (SyncDriverError OpenAiChatGpt ("Failed parsing /backend-api/conversations wire frame: " <> err))
    Right resps -> Right (itemsToSummaries baseOrigin (concatMap (.olrItems) resps))

fetchOpenAiSessionInPage :: CdpSession -> Int -> IO (Either CdpError InPageSessionResult)
fetchOpenAiSessionInPage sess timeoutMs = do
  let jsExpr =
        T.unlines
          [ "(async () => {"
          , "  try {"
          , "    const sRes = await fetch('/api/auth/session', { credentials: 'include' });"
          , "    if (sRes.status === 404) {"
          , "      return JSON.stringify({ hasEndpoint: false, authRequired: false, httpStatus: 404, accessToken: null, error: null });"
          , "    }"
          , "    if (sRes.status === 401 || sRes.status === 403) {"
          , "      return JSON.stringify({ hasEndpoint: true, authRequired: true, httpStatus: sRes.status, accessToken: null, error: null });"
          , "    }"
          , "    if (!sRes.ok) {"
          , "      return JSON.stringify({ hasEndpoint: true, authRequired: false, httpStatus: sRes.status, accessToken: null, error: 'http_' + sRes.status });"
          , "    }"
          , "    const sJson = await sRes.json();"
          , "    const token = (sJson && typeof sJson.accessToken === 'string' && sJson.accessToken.length > 0) ? sJson.accessToken : null;"
          , "    return JSON.stringify({ hasEndpoint: true, authRequired: !token, httpStatus: sRes.status, accessToken: token, error: token ? null : 'missing_access_token' });"
          , "  } catch (e) {"
          , "    return JSON.stringify({ hasEndpoint: false, authRequired: false, httpStatus: null, accessToken: null, error: String(e) });"
          , "  }"
          , "})()"
          ]
  eiTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiTxt of
    Left err -> Left err
    Right jsonTxt ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String InPageSessionResult) of
        Left decErr -> Left (CdpUnexpectedPayload ("Failed decoding OpenAI session result: " <> T.pack decErr))
        Right res -> Right res

fetchOpenAiListPageInPage :: CdpSession -> Int -> Text -> Int -> Int -> IO (Either CdpError InPagePageResult)
fetchOpenAiListPageInPage sess timeoutMs token offset limit = do
  let escapedTok = escapeJsSingleQuoted token
      jsExpr =
        T.unlines
          [ "(async () => {"
          , "  try {"
          , "    const url = '/backend-api/conversations?offset=" <> T.pack (show offset) <> "&limit=" <> T.pack (show limit) <> "&order=updated';"
          , "    const cRes = await fetch(url, {"
          , "      headers: { 'Authorization': 'Bearer " <> escapedTok <> "' },"
          , "      credentials: 'include'"
          , "    });"
          , "    if (cRes.status === 401 || cRes.status === 403) {"
          , "      return JSON.stringify({ authRequired: true, rateLimited: false, retryAfterSec: null, httpStatus: cRes.status, body: null, error: null });"
          , "    }"
          , "    if (cRes.status === 429) {"
          , "      const ra = parseInt(cRes.headers.get('retry-after') || '', 10);"
          , "      const retryAfterSec = Number.isFinite(ra) && ra > 0 ? ra : null;"
          , "      return JSON.stringify({ authRequired: false, rateLimited: true, retryAfterSec, httpStatus: 429, body: null, error: 'http_429' });"
          , "    }"
          , "    if (!cRes.ok) {"
          , "      return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: cRes.status, body: null, error: 'http_' + cRes.status });"
          , "    }"
          , "    const rawText = await cRes.text();"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: cRes.status, body: rawText, error: null });"
          , "  } catch (e) {"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: null, body: null, error: String(e) });"
          , "  }"
          , "})()"
          ]
  eiTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiTxt of
    Left err -> Left err
    Right jsonTxt ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String InPagePageResult) of
        Left decErr -> Left (CdpUnexpectedPayload ("Failed decoding OpenAI list page result: " <> T.pack decErr))
        Right res -> Right res

-- | Backwards-compatible single-thread capture wrapper.
captureOpenAiThread ::
  CdpSession ->
  BrowserConfig ->
  OaiThreadSummary ->
  IO (Either SyncError OpenAiThreadCapture)
captureOpenAiThread sess cfg summary = do
  outcome <- captureOpenAiThreadWithToken sess cfg Nothing summary
  pure $ case outcome of
    OaiCaptured cap -> Right cap
    OaiRateLimited _ msg -> Left (SyncDriverError OpenAiChatGpt msg)
    OaiCaptureError err -> Left err

-- | Capture a single ChatGPT conversation using a pre-fetched Bearer token
-- (0 extra /api/auth/session calls per thread!), returning an explicit
-- 'OaiRateLimited' outcome on HTTP 429 so the caller can back off or stop cleanly.
-- Falls back to tab navigation + passive network tap when no token is provided
-- (e.g. local FixtureServer).
captureOpenAiThreadWithToken ::
  CdpSession ->
  BrowserConfig ->
  Maybe Text ->
  OaiThreadSummary ->
  IO OpenAiCaptureOutcome
captureOpenAiThreadWithToken sess cfg mbToken summary =
  case mbToken of
    Nothing -> do
      eiNavCap <- captureOpenAiThreadViaNavigation sess cfg summary
      pure $ case eiNavCap of
        Left err -> OaiCaptureError err
        Right cap -> OaiCaptured cap
    Just token -> do
      eiPage <- fetchOpenAiConversationWithTokenInPage sess cfg.commandTimeoutMsBC token summary.otsThreadId
      now <- getCurrentTime
      pure $ case eiPage of
        Left cdpErr -> OaiCaptureError (SyncCdpError cdpErr)
        Right res
          | res.ipprAuthRequired ->
              OaiCaptureError (SyncAuthRequired OpenAiChatGpt "openai_http_401_403")
          | res.ipprRateLimited ->
              OaiRateLimited
                res.ipprRetryAfterSec
                ( "HTTP 429 rate limited on /backend-api/conversation/"
                    <> summary.otsThreadId
                    <> maybe "" (\s -> " (retry-after=" <> T.pack (show s) <> "s)") res.ipprRetryAfterSec
                )
          | otherwise ->
              case res.ipprBody of
                Nothing ->
                  OaiCaptureError
                    ( SyncDriverError
                        OpenAiChatGpt
                        ( "In-page fetch failed for /backend-api/conversation/"
                            <> summary.otsThreadId
                            <> " (status="
                            <> T.pack (show res.ipprHttpStatus)
                            <> ", err="
                            <> fromMaybe "none" res.ipprError
                            <> ")"
                        )
                    )
                Just bodyTxt ->
                  let rawBytes = TE.encodeUtf8 bodyTxt
                   in case parseOaiPagesBytes [rawBytes] of
                        Left parseErr ->
                          OaiCaptureError
                            ( SyncDriverError
                                OpenAiChatGpt
                                ("Failed parsing /backend-api/conversation/" <> summary.otsThreadId <> ": " <> parseErr)
                            )
                        Right parsedWire ->
                          OaiCaptured
                            OpenAiThreadCapture
                              { oatcSummary = summary
                              , oatcWire = parsedWire
                              , oatcRawJson = serializeOaiRawPages [rawBytes]
                              , oatcCapturedAt = now
                              }

fetchOpenAiConversationWithTokenInPage ::
  CdpSession ->
  Int ->
  Text ->
  Text ->
  IO (Either CdpError InPagePageResult)
fetchOpenAiConversationWithTokenInPage sess timeoutMs token threadId = do
  let escapedTok = escapeJsSingleQuoted token
      escapedTid = escapeJsSingleQuoted threadId
      jsExpr =
        T.unlines
          [ "(async () => {"
          , "  try {"
          , "    const cRes = await fetch('/backend-api/conversation/" <> escapedTid <> "', {"
          , "      headers: { 'Authorization': 'Bearer " <> escapedTok <> "' },"
          , "      credentials: 'include'"
          , "    });"
          , "    if (cRes.status === 401 || cRes.status === 403) {"
          , "      return JSON.stringify({ authRequired: true, rateLimited: false, retryAfterSec: null, httpStatus: cRes.status, body: null, error: null });"
          , "    }"
          , "    if (cRes.status === 429) {"
          , "      const ra = parseInt(cRes.headers.get('retry-after') || '', 10);"
          , "      const retryAfterSec = Number.isFinite(ra) && ra > 0 ? ra : null;"
          , "      return JSON.stringify({ authRequired: false, rateLimited: true, retryAfterSec, httpStatus: 429, body: null, error: 'http_429' });"
          , "    }"
          , "    if (!cRes.ok) {"
          , "      return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: cRes.status, body: null, error: 'http_' + cRes.status });"
          , "    }"
          , "    const bodyText = await cRes.text();"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: cRes.status, body: bodyText, error: null });"
          , "  } catch (e) {"
          , "    return JSON.stringify({ authRequired: false, rateLimited: false, retryAfterSec: null, httpStatus: null, body: null, error: String(e) });"
          , "  }"
          , "})()"
          ]
  eiTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiTxt of
    Left err -> Left err
    Right jsonTxt ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String InPagePageResult) of
        Left decErr -> Left (CdpUnexpectedPayload ("Failed decoding OpenAI in-page conv result: " <> T.pack decErr))
        Right res -> Right res

captureOpenAiThreadViaNavigation ::
  CdpSession ->
  BrowserConfig ->
  OaiThreadSummary ->
  IO (Either SyncError OpenAiThreadCapture)
captureOpenAiThreadViaNavigation sess cfg summary = do
  let convUrlPred :: Text -> Bool
      convUrlPred u =
        "/backend-api/conversation/" `T.isInfixOf` u
          && summary.otsThreadId `T.isInfixOf` u

  eiTapped <-
    withNetworkTap sess cfg convUrlPred $ do
      eiNav <- navigateAndSettle sess cfg summary.otsUrl
      case eiNav of
        Left err -> pure (Left err)
        Right () -> do
          eiAuth <- checkOpenAiAuth sess cfg.commandTimeoutMsBC
          case eiAuth of
            Left err -> pure (Left err)
            Right authPayload -> do
              _ <- scrollConversationTop sess cfg.commandTimeoutMsBC
              pure (Right authPayload)

  now <- getCurrentTime
  case eiTapped of
    Left cdpErr -> pure (Left (SyncCdpError cdpErr))
    Right (authPayload, wireFrames) ->
      case authPayload.acpAuthChallenge of
        Just reason | not (T.null (T.strip reason)) ->
          pure (Left (SyncAuthRequired OpenAiChatGpt (T.strip reason)))
        _ ->
          case [wf | wf <- wireFrames, wf.statusWF == 401 || wf.statusWF == 403] of
            (_ : _) ->
              pure (Left (SyncAuthRequired OpenAiChatGpt "openai_http_401_403"))
            [] -> do
              let rawPages = [TE.encodeUtf8 wf.bodyWF | wf <- wireFrames, wf.statusWF >= 200 && wf.statusWF < 300]
              case parseOaiPagesBytes rawPages of
                Left parseErr ->
                  pure
                    ( Left
                        ( SyncDriverError
                            OpenAiChatGpt
                            ("Failed parsing /backend-api/conversation/" <> summary.otsThreadId <> ": " <> parseErr)
                        )
                    )
                Right parsedWire -> do
                  let _hasMore =
                        case parsedWire of
                          OaiV2Wire {ov2PageInfo = Just pi} -> pi.opiHasPreviousPage
                          _ -> False
                      rawJson = serializeOaiRawPages rawPages
                  pure $
                    Right
                      OpenAiThreadCapture
                        { oatcSummary = summary
                        , oatcWire = parsedWire
                        , oatcRawJson = rawJson
                        , oatcCapturedAt = now
                        }

checkOpenAiAuth :: CdpSession -> Int -> IO (Either CdpError AuthCheckPayload)
checkOpenAiAuth sess timeoutMs = do
  let jsExpr =
        T.unlines
          [ "(() => {"
          , "  const href = String(window.location && window.location.href || '');"
          , "  const title = String(document.title || '');"
          , "  let authChallenge = null;"
          , "  if (title.includes('Just a moment') || document.querySelector('#challenge-running, iframe[src*=\"challenges.cloudflare.com\"]')) {"
          , "    authChallenge = 'cloudflare_turnstile_challenge';"
          , "  } else if (href.includes('/auth/login') || href.includes('auth.openai.com') || href.includes('auth0.openai.com')) {"
          , "    authChallenge = 'openai_login_redirect';"
          , "  }"
          , "  return JSON.stringify({ finalUrl: href, authChallenge });"
          , "})()"
          ]
  eiTxt <- evalJsText sess timeoutMs jsExpr
  pure $ case eiTxt of
    Left err -> Left err
    Right jsonTxt ->
      case (eitherDecodeStrict (TE.encodeUtf8 jsonTxt) :: Either String AuthCheckPayload) of
        Left decErr -> Left (CdpUnexpectedPayload ("Failed decoding OpenAI auth probe: " <> T.pack decErr))
        Right payload -> Right payload

scrollConversationTop :: CdpSession -> Int -> IO (Either CdpError Text)
scrollConversationTop sess timeoutMs =
  evalJsText
    sess
    timeoutMs
    ( T.unlines
        [ "(async () => {"
        , "  const sleep = ms => new Promise(r => setTimeout(r, ms));"
        , "  const scroller = document.querySelector('main [class*=\"overflow-y-auto\"], main') || document.scrollingElement;"
        , "  if (scroller) {"
        , "    for (let i = 0; i < 3; i++) {"
        , "      scroller.scrollTop = 0;"
        , "      await sleep(120);"
        , "    }"
        , "  }"
        , "  return 'ok';"
        , "})()"
        ]
    )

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
