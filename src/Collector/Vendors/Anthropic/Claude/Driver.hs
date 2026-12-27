{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Collector.Vendors.Anthropic.Claude.Driver
  ( ClaudeThreadCapture (..)
  , selectClaudeCandidates
  , discoverClaudeConversations
  , captureClaudeThread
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

data ClaudeThreadCapture = ClaudeThreadCapture
  { ctcSummary :: ClaudeThreadSummary
  , ctcWire :: ClaudeConversationWire
  , ctcRawJson :: BS.ByteString
  , ctcCapturedAt :: UTCTime
  }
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

-- | Navigate to the Claude entry URL (e.g. https://claude.ai/new) with a
-- pre-navigation network tap on @/api/organizations@ and @/chat_conversations@,
-- detect Cloudflare Turnstile or login redirects, and decode thread summaries.
discoverClaudeConversations ::
  CdpSession ->
  BrowserConfig ->
  Text ->
  IO (Either SyncError [ClaudeThreadSummary])
discoverClaudeConversations sess cfg entryUrl = do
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
              let okFrames = [wf | wf <- wireFrames, wf.statusWF >= 200 && wf.statusWF < 300]
                  orgFrames =
                    [ wf
                    | wf <- okFrames
                    , not ("/chat_conversations" `T.isInfixOf` wf.urlWF)
                    ]
                  listFrames =
                    [ wf
                    | wf <- okFrames
                    , "/chat_conversations" `T.isInfixOf` wf.urlWF
                    , not ("/chat_conversations/" `T.isInfixOf` wf.urlWF)
                    ]
                  mbOrgId =
                    listToMaybe
                      [ org.coUuid
                      | wf <- orgFrames
                      , Right orgs <- [parseClaudeOrgsBytes (TE.encodeUtf8 wf.bodyWF)]
                      , org <- orgs
                      ]
                  parsedItems =
                    concat
                      [ items
                      | wf <- listFrames
                      , Right items <- [parseClaudeListBytes (TE.encodeUtf8 wf.bodyWF)]
                      ]
                  summaries =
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
                      | item <- parsedItems
                      , not (T.null (T.strip item.cliUuid))
                      ]
              pure (Right summaries)

-- | Open a candidate Claude thread URL with pre-navigation network tapping on
-- @/chat_conversations/<uuid>@ to capture the complete @chat_messages@ tree.
captureClaudeThread ::
  CdpSession ->
  BrowserConfig ->
  ClaudeThreadSummary ->
  IO (Either SyncError ClaudeThreadCapture)
captureClaudeThread sess cfg summary = do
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
