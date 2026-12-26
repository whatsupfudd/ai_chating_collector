{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Infra.Browser.TabSession
  ( ensureAnchorTab
  , withEphemeralTab
  , enablePageDomains
  , navigateAndSettle
  , withNetworkTap
  ) where

import Collector.Core.Config (BrowserConfig (..))
import Collector.Core.Types (CapturedWireFrame (..), CdpError (..))
import Collector.Infra.Browser.CdpClient
  ( CdpEvent (..)
  , CdpSession
  , CdpTargetInfo (..)
  , closeTargetTab
  , listTargets
  , openTargetTab
  , sendCdp
  , subscribeEvents
  , withCdpSession
  )
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.STM
  ( TChan
  , TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , orElse
  , readTChan
  , readTVar
  , registerDelay
  , retry
  , writeTVar
  )
import qualified Control.Exception as Cexc
import Control.Monad (void)
import Data.Aeson (Value (..), object, (.:), (.:?), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime)
import qualified System.Timeout as Timeout

data PendingWireMeta = PendingWireMeta
  { pwmRequestId :: Text
  , pwmTimestamp :: UTCTime
  , pwmUrl :: Text
  , pwmStatus :: Int
  , pwmMimeType :: Text
  }
  deriving stock (Eq, Show)

-- | Keep at least one persistent about:blank page target open so closing an
-- ephemeral interrogation tab does not exit the developer's Chromium process.
ensureAnchorTab :: BrowserConfig -> IO (Either CdpError ())
ensureAnchorTab cfg = do
  eiTargets <- listTargets cfg
  case eiTargets of
    Left err -> pure $ Left err
    Right targets ->
      let pageTargets = [t | t <- targets, t.targetTypeTI == "page"]
       in if null pageTargets
            then fmap (const ()) <$> openTargetTab cfg "about:blank"
            else pure $ Right ()

-- | Open a fresh isolated tab at about:blank, attach CDP domains prior to any
-- navigation, execute the caller's action, and close the tab unconditionally.
withEphemeralTab ::
  BrowserConfig ->
  (CdpTargetInfo -> CdpSession -> IO (Either CdpError a)) ->
  IO (Either CdpError a)
withEphemeralTab cfg action = do
  eiAnchor <- ensureAnchorTab cfg
  case eiAnchor of
    Left err -> pure $ Left err
    Right () ->
      Cexc.bracket
        (openTargetTab cfg "about:blank")
        ( \eiTarget ->
            for_ eiTarget $ \tgt ->
              void (closeTargetTab cfg tgt.targetIdTI)
        )
        ( \eiTarget ->
            case eiTarget of
              Left err -> pure $ Left err
              Right tgt ->
                case tgt.wsUrlTI of
                  Nothing ->
                    pure . Left . CdpUnexpectedPayload $
                      "Target " <> tgt.targetIdTI <> " missing webSocketDebuggerUrl"
                  Just wsUrl -> do
                    eiNested <-
                      withCdpSession wsUrl $ \sess -> do
                        eiEnabled <- enablePageDomains sess cfg
                        case eiEnabled of
                          Left err -> pure $ Left err
                          Right () -> action tgt sess
                    pure $ case eiNested of
                      Left outerErr -> Left outerErr
                      Right innerRes -> innerRes
        )

enablePageDomains :: CdpSession -> BrowserConfig -> IO (Either CdpError ())
enablePageDomains sess cfg = do
  let totalBuf = max 8 cfg.maxNetworkBufferMbBC * 1024 * 1024
      resBuf = max 4 (cfg.maxNetworkBufferMbBC `div` 2) * 1024 * 1024
      tmo = cfg.commandTimeoutMsBC
  r1 <- sendCdp sess tmo "Page.enable" (object [])
  r2 <- sendCdp sess tmo "Runtime.enable" (object [])
  r3 <-
    sendCdp
      sess
      tmo
      "Network.enable"
      ( object
          [ "maxTotalBufferSize" .= totalBuf
          , "maxResourceBufferSize" .= resBuf
          ]
      )
  r4 <- sendCdp sess tmo "Network.setCacheDisabled" (object ["cacheDisabled" .= True])
  pure $ case (r1, r2, r3, r4) of
    (Left e, _, _, _) -> Left e
    (_, Left e, _, _) -> Left e
    (_, _, Left e, _) -> Left e
    (_, _, _, Left e) -> Left e
    _ -> Right ()

-- | Navigate to targetUrl, wait for Page.loadEventFired, and then wait for
-- in-flight XHR/fetch activity to settle (up to navigationWaitMsBC).
navigateAndSettle :: CdpSession -> BrowserConfig -> Text -> IO (Either CdpError ())
navigateAndSettle sess cfg targetUrl = do
  evtChan <- subscribeEvents sess
  loadedVar <- newTVarIO False
  inflightVar <- newTVarIO (Set.empty :: Set Text)
  stopVar <- newTVarIO False

  withAsync (trackNavEvents evtChan stopVar loadedVar inflightVar) $ \_ -> do
    let runNav = do
          eiNav <- sendCdp sess cfg.commandTimeoutMsBC "Page.navigate" (object ["url" .= targetUrl])
          case eiNav of
            Left err -> pure $ Left err
            Right navVal ->
              case extractNavError navVal of
                Just netErr ->
                  pure $ Left (CdpProtocolError "Page.navigate" (-1) netErr)
                Nothing -> do
                  mbLoaded <-
                    Timeout.timeout (max 1000 cfg.commandTimeoutMsBC * 1000) $
                      atomically $ do
                        loaded <- readTVar loadedVar
                        if loaded then pure () else retry
                  case mbLoaded of
                    Nothing ->
                      pure $ Left (CdpCommandTimeout "Page.loadEventFired" cfg.commandTimeoutMsBC)
                    Just () -> do
                      waitForNetworkQuiet inflightVar cfg.navigationWaitMsBC
                      pure $ Right ()
    Cexc.finally runNav (atomically (writeTVar stopVar True))

extractNavError :: Value -> Maybe Text
extractNavError val =
  case val of
    Object o ->
      case parseMaybe (.:? "errorText") o of
        Just (Just errTxt) | not (T.null (T.strip errTxt)) -> Just errTxt
        _ -> Nothing
    _ -> Nothing

trackNavEvents :: TChan CdpEvent -> TVar Bool -> TVar Bool -> TVar (Set Text) -> IO ()
trackNavEvents evtChan stopVar loadedVar inflightVar = loop
  where
    loop = do
      mbEvt <-
        atomically $
          (Just <$> readTChan evtChan)
            `orElse` do
              stopped <- readTVar stopVar
              if stopped then pure Nothing else retry
      case mbEvt of
        Nothing -> pure ()
        Just evt -> do
          case evt.eventMethodCE of
            "Page.loadEventFired" ->
              atomically $ writeTVar loadedVar True
            "Network.requestWillBeSent" ->
              for_ (extractRequestId evt.eventParamsCE) $ \rid ->
                atomically $ modifyTVar' inflightVar (Set.insert rid)
            "Network.loadingFinished" ->
              for_ (extractRequestId evt.eventParamsCE) $ \rid ->
                atomically $ modifyTVar' inflightVar (Set.delete rid)
            "Network.loadingFailed" ->
              for_ (extractRequestId evt.eventParamsCE) $ \rid ->
                atomically $ modifyTVar' inflightVar (Set.delete rid)
            _ -> pure ()
          loop

waitForNetworkQuiet :: TVar (Set Text) -> Int -> IO ()
waitForNetworkQuiet inflightVar maxWaitMs
  | maxWaitMs <= 0 = pure ()
  | otherwise = do
      let quietWindowMs = min 300 (max 60 (maxWaitMs `div` 4))
      threadDelay (min 120 maxWaitMs * 1000)
      let step remainingMs =
            if remainingMs <= 0
              then pure ()
              else do
                let sliceMs = min quietWindowMs remainingMs
                timer <- registerDelay (sliceMs * 1000)
                becameBusy <-
                  atomically $ do
                    inflight <- readTVar inflightVar
                    if not (Set.null inflight)
                      then pure True
                      else do
                        done <- readTVar timer
                        if done then pure False else retry
                if becameBusy
                  then do
                    drainTimer <- registerDelay (sliceMs * 1000)
                    atomically $ do
                      inflight <- readTVar inflightVar
                      done <- readTVar drainTimer
                      if Set.null inflight || done then pure () else retry
                    step (remainingMs - sliceMs)
                  else threadDelay 40000
      step (maxWaitMs - min 120 maxWaitMs)

-- | Subscribe to Network events BEFORE executing innerAction, then pull
-- full response bodies for every completed request matching urlPredicate.
withNetworkTap ::
  CdpSession ->
  BrowserConfig ->
  (Text -> Bool) ->
  IO (Either CdpError a) ->
  IO (Either CdpError (a, [CapturedWireFrame]))
withNetworkTap sess cfg urlPredicate innerAction = do
  tapChan <- subscribeEvents sess
  stopVar <- newTVarIO False
  pendingVar <- newTVarIO (Map.empty :: Map Text PendingWireMeta)
  completedVar <- newTVarIO ([] :: [PendingWireMeta])

  let collector = do
        mbEvt <-
          atomically $
            (Just <$> readTChan tapChan)
              `orElse` do
                stopped <- readTVar stopVar
                if stopped then pure Nothing else retry
        case mbEvt of
          Nothing -> pure ()
          Just evt -> do
            handleTapEvent urlPredicate pendingVar completedVar evt
            collector

  withAsync collector $ \collectorAsync -> do
    eiRes <- Cexc.finally innerAction (atomically (writeTVar stopVar True))
    _ <- Cexc.try (wait collectorAsync) :: IO (Either Cexc.SomeException ())
    case eiRes of
      Left err -> pure $ Left err
      Right val -> do
        finishedMetas <- reverse <$> atomically (readTVar completedVar)
        frames <- catMaybes <$> mapM (fetchWireBody sess cfg.commandTimeoutMsBC) finishedMetas
        pure $ Right (val, frames)

handleTapEvent ::
  (Text -> Bool) ->
  TVar (Map Text PendingWireMeta) ->
  TVar [PendingWireMeta] ->
  CdpEvent ->
  IO ()
handleTapEvent urlPredicate pendingVar completedVar evt =
  case evt.eventMethodCE of
    "Network.responseReceived" ->
      case parseResponseMeta evt.eventParamsCE of
        Nothing -> pure ()
        Just (reqId, rUrl, rStatus, rMime)
          | urlPredicate rUrl -> do
              now <- getCurrentTime
              let meta =
                    PendingWireMeta
                      { pwmRequestId = reqId
                      , pwmTimestamp = now
                      , pwmUrl = rUrl
                      , pwmStatus = rStatus
                      , pwmMimeType = rMime
                      }
              atomically $ modifyTVar' pendingVar (Map.insert reqId meta)
          | otherwise -> pure ()
    "Network.loadingFinished" ->
      for_ (extractRequestId evt.eventParamsCE) $ \reqId ->
        atomically $ do
          pending <- readTVar pendingVar
          case Map.lookup reqId pending of
            Nothing -> pure ()
            Just meta -> do
              writeTVar pendingVar (Map.delete reqId pending)
              modifyTVar' completedVar (meta :)
    "Network.loadingFailed" ->
      for_ (extractRequestId evt.eventParamsCE) $ \reqId ->
        atomically $ modifyTVar' pendingVar (Map.delete reqId)
    _ -> pure ()

extractRequestId :: Value -> Maybe Text
extractRequestId val =
  case val of
    Object o -> parseMaybe (.: "requestId") o
    _ -> Nothing

parseResponseMeta :: Value -> Maybe (Text, Text, Int, Text)
parseResponseMeta val =
  case val of
    Object o ->
      flip parseMaybe o $ \root -> do
        reqId <- root .: "requestId"
        respObj <- root .: "response"
        rUrl <- respObj .: "url"
        rStatus <- fromMaybe 200 <$> (respObj .:? "status")
        rMime <- fromMaybe "application/octet-stream" <$> (respObj .:? "mimeType")
        pure (reqId, rUrl, rStatus, rMime)
    _ -> Nothing

fetchWireBody :: CdpSession -> Int -> PendingWireMeta -> IO (Maybe CapturedWireFrame)
fetchWireBody sess timeoutMs meta = do
  eiBodyVal <-
    sendCdp
      sess
      timeoutMs
      "Network.getResponseBody"
      (object ["requestId" .= meta.pwmRequestId])
  case eiBodyVal of
    Left _ -> pure Nothing
    Right (Object o) ->
      let bodyTxt = fromMaybe "" (parseMaybe (.: "body") o)
          isB64 = fromMaybe False (parseMaybe (.: "base64Encoded") o)
       in pure . Just $
            CapturedWireFrame
              { requestIdWF = meta.pwmRequestId
              , timestampWF = meta.pwmTimestamp
              , urlWF = meta.pwmUrl
              , statusWF = meta.pwmStatus
              , mimeTypeWF = meta.pwmMimeType
              , base64EncodedWF = isB64
              , bodyWF = bodyTxt
              }
    Right _ -> pure Nothing
