{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Infra.Browser.CdpClient
  ( BrowserVersionInfo (..)
  , CdpTargetInfo (..)
  , CdpEvent (..)
  , CdpSession (..)
  , getBrowserVersion
  , listTargets
  , openTargetTab
  , closeTargetTab
  , parseWsEndpoint
  , withCdpSession
  , sendCdp
  , subscribeEvents
  , evalJsValue
  , evalJsText
  ) where

import Collector.Core.Config (BrowserConfig (..))
import Collector.Core.Types (CdpError (..))
import Collector.Infra.Browser.Endpoint
  ( formatUrlHost
  , resolveCdpDialHost
  , rewriteWsDebuggerUrl
  , stripIpv6Brackets
  )
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM
  ( TChan
  , TMVar
  , TVar
  , atomically
  , dupTChan
  , modifyTVar'
  , newBroadcastTChanIO
  , newEmptyTMVar
  , newTVarIO
  , putTMVar
  , readTVar
  , takeTMVar
  , tryPutTMVar
  , writeTChan
  , writeTVar
  )
import qualified Control.Exception as Cexc
import Data.Aeson
  ( FromJSON (..)
  , Object
  , Value (..)
  , decode
  , eitherDecode
  , encode
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (for_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client
  ( Manager
  , Request (..)
  , Response
  , defaultManagerSettings
  , httpLbs
  , managerResponseTimeout
  , newManager
  , parseRequest
  , responseBody
  , responseStatus
  , responseTimeoutMicro
  )
import Network.HTTP.Types.Status (statusCode)
import Network.URI (URI (..), URIAuth (..), parseURI)
import qualified Network.WebSockets as WS
import qualified System.Timeout as Timeout
import Text.Read (readMaybe)

data BrowserVersionInfo = BrowserVersionInfo
  { browserNameBV :: Text
  , protocolVersionBV :: Text
  , userAgentBV :: Text
  , wsDebuggerUrlBV :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON BrowserVersionInfo where
  parseJSON = withObject "BrowserVersionInfo" $ \o ->
    BrowserVersionInfo
      <$> (fromMaybe "unknown" <$> (o .:? "Browser"))
      <*> (fromMaybe "1.3" <$> (o .:? "Protocol-Version"))
      <*> (fromMaybe "" <$> (o .:? "User-Agent"))
      <*> (o .:? "webSocketDebuggerUrl")

data CdpTargetInfo = CdpTargetInfo
  { targetIdTI :: Text
  , targetTypeTI :: Text
  , targetTitleTI :: Text
  , targetUrlTI :: Text
  , wsUrlTI :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON CdpTargetInfo where
  parseJSON = withObject "CdpTargetInfo" $ \o ->
    CdpTargetInfo
      <$> o .: "id"
      <*> (fromMaybe "page" <$> (o .:? "type"))
      <*> (fromMaybe "" <$> (o .:? "title"))
      <*> (fromMaybe "" <$> (o .:? "url"))
      <*> (o .:? "webSocketDebuggerUrl")

data CdpEvent = CdpEvent
  { eventMethodCE :: Text
  , eventParamsCE :: Value
  }
  deriving stock (Eq, Show)

data CdpSession = CdpSession
  { wsConnCS :: WS.Connection
  , sendLockCS :: MVar ()
  , nextRpcIdCS :: TVar Int
  , pendingRpcsCS :: TVar (Map Int (TMVar (Either CdpError Value)))
  , eventChanCS :: TChan CdpEvent
  , closedReasonCS :: TVar (Maybe Text)
  }

mkCdpHttpManager :: Int -> IO Manager
mkCdpHttpManager timeoutMs =
  newManager
    defaultManagerSettings
      { managerResponseTimeout = responseTimeoutMicro (max 2000 timeoutMs * 1000)
      }

cdpDialBaseUrl :: BrowserConfig -> IO (Either CdpError (Text, String))
cdpDialBaseUrl cfg = do
  eiDialHost <- resolveCdpDialHost cfg.cdpHostBC cfg.cdpPortBC
  pure $
    fmap
      (\dialHost -> (dialHost, "http://" <> T.unpack (formatUrlHost dialHost) <> ":" <> show cfg.cdpPortBC))
      eiDialHost

normalizeVersionInfo :: BrowserConfig -> Text -> BrowserVersionInfo -> BrowserVersionInfo
normalizeVersionInfo cfg dialHost info =
  info {wsDebuggerUrlBV = fmap (rewriteWsDebuggerUrl cfg dialHost) info.wsDebuggerUrlBV}

normalizeTargetInfo :: BrowserConfig -> Text -> CdpTargetInfo -> CdpTargetInfo
normalizeTargetInfo cfg dialHost tgt =
  tgt {wsUrlTI = fmap (rewriteWsDebuggerUrl cfg dialHost) tgt.wsUrlTI}

getBrowserVersion :: BrowserConfig -> IO (Either CdpError BrowserVersionInfo)
getBrowserVersion cfg = do
  eiBase <- cdpDialBaseUrl cfg
  case eiBase of
    Left err -> pure $ Left err
    Right (dialHost, baseUrl) -> do
      mgr <- mkCdpHttpManager (min 5000 cfg.commandTimeoutMsBC)
      let url = baseUrl <> "/json/version"
      eiResp <- Cexc.try $ do
        req <- parseRequest url
        httpLbs req mgr
      case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of
        Left ex ->
          pure . Left . CdpHttpError $
            "Cannot reach Chromium CDP at "
              <> cfg.cdpHostBC
              <> ":"
              <> T.pack (show cfg.cdpPortBC)
              <> " ("
              <> T.pack (show ex)
              <> "). Launch Chromium with --remote-debugging-port="
              <> T.pack (show cfg.cdpPortBC)
              <> " or enable autoLaunch."
        Right resp ->
          let code = statusCode (responseStatus resp)
           in if code < 200 || code >= 300
                then pure . Left . CdpHttpError $ "HTTP " <> T.pack (show code) <> " from " <> T.pack url
                else case eitherDecode (responseBody resp) of
                  Left err -> pure . Left . CdpUnexpectedPayload $ T.pack err
                  Right info -> pure . Right $ normalizeVersionInfo cfg dialHost info

listTargets :: BrowserConfig -> IO (Either CdpError [CdpTargetInfo])
listTargets cfg = do
  eiBase <- cdpDialBaseUrl cfg
  case eiBase of
    Left err -> pure $ Left err
    Right (dialHost, baseUrl) -> do
      mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC
      let url = baseUrl <> "/json/list"
      eiResp <- Cexc.try $ do
        req <- parseRequest url
        httpLbs req mgr
      case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of
        Left ex -> pure . Left . CdpHttpError $ T.pack (show ex)
        Right resp ->
          case eitherDecode (responseBody resp) of
            Left err -> pure . Left . CdpUnexpectedPayload $ T.pack err
            Right targets -> pure . Right $ map (normalizeTargetInfo cfg dialHost) targets

openTargetTab :: BrowserConfig -> Text -> IO (Either CdpError CdpTargetInfo)
openTargetTab cfg initialUrl = do
  eiBase <- cdpDialBaseUrl cfg
  case eiBase of
    Left err -> pure $ Left err
    Right (dialHost, baseUrl) -> do
      mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC
      let url = baseUrl <> "/json/new?" <> T.unpack initialUrl
      eiPut <- Cexc.try $ do
        baseReq <- parseRequest url
        let putReq = baseReq {method = "PUT"}
        resp <- httpLbs putReq mgr
        if statusCode (responseStatus resp) == 405
          then httpLbs baseReq mgr
          else pure resp
      case (eiPut :: Either Cexc.SomeException (Response BL.ByteString)) of
        Left ex -> pure . Left . CdpHttpError $ "Failed to open new CDP tab: " <> T.pack (show ex)
        Right resp ->
          let code = statusCode (responseStatus resp)
           in if code < 200 || code >= 300
                then pure . Left . CdpHttpError $ "HTTP " <> T.pack (show code) <> " opening CDP tab"
                else case eitherDecode (responseBody resp) of
                  Left err -> pure . Left . CdpUnexpectedPayload $ "Invalid /json/new payload: " <> T.pack err
                  Right target -> pure . Right $ normalizeTargetInfo cfg dialHost target

closeTargetTab :: BrowserConfig -> Text -> IO (Either CdpError ())
closeTargetTab cfg targetId = do
  eiBase <- cdpDialBaseUrl cfg
  case eiBase of
    Left err -> pure $ Left err
    Right (_, baseUrl) -> do
      mgr <- mkCdpHttpManager cfg.commandTimeoutMsBC
      let url = baseUrl <> "/json/close/" <> T.unpack targetId
      eiResp <- Cexc.try $ do
        req <- parseRequest url
        httpLbs req mgr
      case (eiResp :: Either Cexc.SomeException (Response BL.ByteString)) of
        Left ex -> pure . Left . CdpHttpError $ "Failed closing CDP tab " <> targetId <> ": " <> T.pack (show ex)
        Right resp ->
          let code = statusCode (responseStatus resp)
           in if code >= 200 && code < 300 || code == 404
                then pure $ Right ()
                else pure . Left . CdpHttpError $ "HTTP " <> T.pack (show code) <> " closing tab " <> targetId

parseWsEndpoint :: Text -> Either CdpError (String, Int, String)
parseWsEndpoint rawWsUrl =
  case parseURI (T.unpack rawWsUrl) of
    Nothing -> Left (CdpInvalidWsUrl rawWsUrl)
    Just uri ->
      case uriAuthority uri of
        Nothing -> Left (CdpInvalidWsUrl rawWsUrl)
        Just auth ->
          let cleanReg = T.unpack (stripIpv6Brackets (T.pack (uriRegName auth)))
              host = if null cleanReg then "127.0.0.1" else cleanReg
              eiPort =
                case uriPort auth of
                  "" -> Right 80
                  ':' : pStr ->
                    case readMaybe pStr of
                      Just p -> Right p
                      Nothing -> Left (CdpInvalidWsUrl rawWsUrl)
                  other ->
                    case readMaybe other of
                      Just p -> Right p
                      Nothing -> Left (CdpInvalidWsUrl rawWsUrl)
              rawPath = uriPath uri <> uriQuery uri
              path = if null rawPath then "/" else rawPath
           in fmap (\p -> (host, p, path)) eiPort

withCdpSession :: Text -> (CdpSession -> IO a) -> IO (Either CdpError a)
withCdpSession wsUrl action =
  case parseWsEndpoint wsUrl of
    Left err -> pure $ Left err
    Right (host, port, path) -> do
      actionEntered <- newIORef False
      let runWs =
            WS.runClient host port path $ \conn -> do
              sendLock <- newMVar ()
              nextIdVar <- newTVarIO 1
              pendingVar <- newTVarIO Map.empty
              bcastChan <- newBroadcastTChanIO
              closedVar <- newTVarIO Nothing
              let sess =
                    CdpSession
                      { wsConnCS = conn
                      , sendLockCS = sendLock
                      , nextRpcIdCS = nextIdVar
                      , pendingRpcsCS = pendingVar
                      , eventChanCS = bcastChan
                      , closedReasonCS = closedVar
                      }
              writeIORef actionEntered True
              withAsync (cdpReaderLoop sess) $ \_ ->
                action sess
      Cexc.catch
        (Right <$> runWs)
        ( \(ex :: Cexc.SomeException) -> do
            case Cexc.fromException ex :: Maybe Cexc.AsyncException of
              Just asyncEx -> Cexc.throwIO asyncEx
              Nothing -> do
                entered <- readIORef actionEntered
                if entered
                  then Cexc.throwIO ex
                  else pure . Left . CdpDisconnected $ T.pack (show ex)
        )

cdpReaderLoop :: CdpSession -> IO ()
cdpReaderLoop sess =
  let loop = do
        rawMsg <- WS.receiveData sess.wsConnCS
        handleIncomingFrame sess rawMsg
        loop
   in Cexc.catch loop $ \(ex :: Cexc.SomeException) ->
        failAllPending sess (T.pack (show ex))

failAllPending :: CdpSession -> Text -> IO ()
failAllPending sess reason =
  atomically $ do
    mbAlready <- readTVar sess.closedReasonCS
    case mbAlready of
      Just _ -> pure ()
      Nothing -> writeTVar sess.closedReasonCS (Just reason)
    pending <- readTVar sess.pendingRpcsCS
    writeTVar sess.pendingRpcsCS Map.empty
    for_ (Map.elems pending) $ \slot ->
      tryPutTMVar slot (Left (CdpDisconnected reason))

handleIncomingFrame :: CdpSession -> BL.ByteString -> IO ()
handleIncomingFrame sess rawMsg =
  case decode rawMsg :: Maybe Object of
    Nothing -> pure ()
    Just obj ->
      case parseMaybe (.: "id") obj :: Maybe Int of
        Just rpcId -> do
          let reply = decodeRpcOutcome obj
          atomically $ do
            pending <- readTVar sess.pendingRpcsCS
            case Map.lookup rpcId pending of
              Nothing -> pure ()
              Just slot -> do
                writeTVar sess.pendingRpcsCS (Map.delete rpcId pending)
                putTMVar slot reply
        Nothing ->
          case parseMaybe (.: "method") obj :: Maybe Text of
            Nothing -> pure ()
            Just evtMethod -> do
              let evtParams = fromMaybe (Object mempty) (parseMaybe (.: "params") obj)
              atomically $ writeTChan sess.eventChanCS (CdpEvent evtMethod evtParams)

decodeRpcOutcome :: Object -> Either CdpError Value
decodeRpcOutcome obj =
  case parseMaybe (.: "error") obj :: Maybe Object of
    Just errObj ->
      let code = fromMaybe (-1) (parseMaybe (.: "code") errObj)
          msg = fromMaybe "Unknown CDP error" (parseMaybe (.: "message") errObj)
       in Left (CdpProtocolError "" code msg)
    Nothing ->
      Right (fromMaybe Null (parseMaybe (.: "result") obj))

subscribeEvents :: CdpSession -> IO (TChan CdpEvent)
subscribeEvents sess = atomically (dupTChan sess.eventChanCS)

sendCdp :: CdpSession -> Int -> Text -> Value -> IO (Either CdpError Value)
sendCdp sess timeoutMs methodName params = do
  eiSlot <- atomically $ do
    mbClosed <- readTVar sess.closedReasonCS
    case mbClosed of
      Just reason -> pure $ Left (CdpDisconnected reason)
      Nothing -> do
        rpcId <- readTVar sess.nextRpcIdCS
        writeTVar sess.nextRpcIdCS (rpcId + 1)
        slot <- newEmptyTMVar
        modifyTVar' sess.pendingRpcsCS (Map.insert rpcId slot)
        pure $ Right (rpcId, slot)
  case eiSlot of
    Left err -> pure $ Left err
    Right (rpcId, slot) -> do
      let payload = encode $ object ["id" .= rpcId, "method" .= methodName, "params" .= params]
      eiSent <- Cexc.try $ withMVar sess.sendLockCS $ \_ -> WS.sendTextData sess.wsConnCS payload
      case (eiSent :: Either Cexc.SomeException ()) of
        Left sendEx -> do
          atomically $ modifyTVar' sess.pendingRpcsCS (Map.delete rpcId)
          pure . Left . CdpDisconnected $ T.pack (show sendEx)
        Right () -> do
          mbReply <- Timeout.timeout (max 1 timeoutMs * 1000) (atomically (takeTMVar slot))
          case mbReply of
            Nothing -> do
              atomically $ modifyTVar' sess.pendingRpcsCS (Map.delete rpcId)
              pure $ Left (CdpCommandTimeout methodName timeoutMs)
            Just (Left (CdpProtocolError _ code msg)) ->
              pure $ Left (CdpProtocolError methodName code msg)
            Just other -> pure other

evalJsValue :: CdpSession -> Int -> Text -> IO (Either CdpError Value)
evalJsValue sess timeoutMs expression = do
  let params =
        object
          [ "expression" .= expression
          , "returnByValue" .= True
          , "awaitPromise" .= True
          ]
  eiVal <- sendCdp sess timeoutMs "Runtime.evaluate" params
  case eiVal of
    Left err -> pure $ Left err
    Right resVal ->
      case extractJsOutcome resVal of
        Left jsErr -> pure $ Left jsErr
        Right outVal -> pure $ Right outVal

extractJsOutcome :: Value -> Either CdpError Value
extractJsOutcome resVal =
  case resVal of
    Object o ->
      case parseMaybe (.: "exceptionDetails") o :: Maybe Value of
        Just excVal -> Left (CdpJsException (extractExceptionSummary excVal))
        Nothing ->
          case parseMaybe parseResultField o of
            Just val -> Right val
            Nothing -> Right Null
    _ -> Left (CdpUnexpectedPayload "Runtime.evaluate did not return an Object")
  where
    parseResultField :: Object -> Parser Value
    parseResultField rootObj = do
      rObj <- rootObj .: "result"
      mbVal <- rObj .:? "value"
      pure (fromMaybe Null mbVal)

    extractExceptionSummary :: Value -> Text
    extractExceptionSummary v =
      case v of
        Object eo ->
          let topTxt = fromMaybe "JS exception" (parseMaybe (.: "text") eo)
              mbDesc = parseMaybe (\x -> (x .: "exception") >>= (.: "description")) eo
           in maybe topTxt (\d -> topTxt <> " (" <> d <> ")") mbDesc
        _ -> "JS exception"

evalJsText :: CdpSession -> Int -> Text -> IO (Either CdpError Text)
evalJsText sess timeoutMs expression = do
  eiVal <- evalJsValue sess timeoutMs expression
  pure $ case eiVal of
    Left err -> Left err
    Right (String txt) -> Right txt
    Right Null -> Right ""
    Right other -> Left (CdpUnexpectedPayload ("Expected JS string, received: " <> T.pack (show other)))
