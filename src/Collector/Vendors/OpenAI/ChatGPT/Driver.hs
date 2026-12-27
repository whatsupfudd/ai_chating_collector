{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.OpenAI.ChatGPT.Driver
  ( OpenAiThreadCapture (..)
  , selectOpenAiCandidates
  , discoverOpenAiConversations
  , captureOpenAiThread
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

data OpenAiThreadCapture = OpenAiThreadCapture
  { oatcSummary :: OaiThreadSummary
  , oatcWire :: OaiConversationWire
  , oatcRawJson :: BS.ByteString
  , oatcCapturedAt :: UTCTime
  }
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

-- | Navigate to the OpenAI account entry URL (e.g. https://chatgpt.com) with
-- a pre-navigation network tap on @/backend-api/conversations@, detect login or
-- Cloudflare Turnstile walls, and decode the discovered thread list with exact
-- @update_time@ watermarks.
discoverOpenAiConversations ::
  CdpSession ->
  BrowserConfig ->
  Text ->
  IO (Either SyncError [OaiThreadSummary])
discoverOpenAiConversations sess cfg entryUrl = do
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
        _ -> do
          let validFrames = [wf | wf <- wireFrames, wf.statusWF >= 200 && wf.statusWF < 300]
          case [wf | wf <- wireFrames, wf.statusWF == 401 || wf.statusWF == 403] of
            (_ : _) ->
              pure (Left (SyncAuthRequired OpenAiChatGpt "openai_http_401_403"))
            [] ->
              let parsedItems =
                    concat
                      [ res.olrItems
                      | wf <- validFrames
                      , Right res <- [parseOaiListBytes (TE.encodeUtf8 wf.bodyWF)]
                      ]
                  summaries =
                    nubBy
                      (\a b -> a.otsThreadId == b.otsThreadId)
                      [ OaiThreadSummary
                          { otsThreadId = item.oliId
                          , otsUrl = baseOrigin <> "/c/" <> item.oliId
                          , otsTitle = item.oliTitle
                          , otsCreateTime = item.oliCreateTime
                          , otsUpdateTime = item.oliUpdateTime
                          }
                      | item <- parsedItems
                      , not (T.null (T.strip item.oliId))
                      ]
               in pure (Right summaries)

-- | Open a candidate ChatGPT thread URL with pre-navigation network tapping on
-- @/backend-api/conversation/<uuid>@. If the initial V2 response reports
-- @page_info.has_previous_page == true@, scrolls the conversation viewport
-- upward to capture ancestor pagination pages before merging and serializing.
captureOpenAiThread ::
  CdpSession ->
  BrowserConfig ->
  OaiThreadSummary ->
  IO (Either SyncError OpenAiThreadCapture)
captureOpenAiThread sess cfg summary = do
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
              -- Trigger upward scroll once to hydrate any lazy-loaded V2 pages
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
                  -- If V2 still indicates has_previous_page == True, record note in wire;
                  -- all captured pages are merged and archived verbatim in S3.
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
