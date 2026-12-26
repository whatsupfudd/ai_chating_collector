{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Infra.Browser.Endpoint
  ( FixturePlan (..)
  , isLoopbackHost
  , isIpLiteral
  , stripIpv6Brackets
  , formatUrlHost
  , parseEndpointLocator
  , resolveCdpDialHost
  , shouldRewriteWsUrl
  , rewriteWsDebuggerUrl
  , detectOutboundLocalIp
  , planFixtureEndpoint
  ) where

import Collector.Core.Config (BrowserConfig (..))
import Collector.Core.Types (CdpError (..))
import qualified Control.Exception as Cexc
import Data.Char (isDigit, isHexDigit)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Network.Socket as Sock
import Network.URI (URI (..), URIAuth (..), parseURI, uriToString)
import Text.Read (readMaybe)

data FixturePlan = FixturePlan
  { fpBindHost :: Text
  , fpAdvertisedHost :: Text
  , fpRequestedPort :: Int
  }
  deriving stock (Eq, Show)

stripIpv6Brackets :: Text -> Text
stripIpv6Brackets raw =
  let s = T.strip raw
   in case T.stripPrefix "[" s >>= T.stripSuffix "]" of
        Just inner -> inner
        Nothing -> s

formatUrlHost :: Text -> Text
formatUrlHost raw =
  let clean = stripIpv6Brackets raw
   in if ":" `T.isInfixOf` clean
        then "[" <> clean <> "]"
        else clean

isLoopbackHost :: Text -> Bool
isLoopbackHost raw =
  let h = T.toLower (stripIpv6Brackets raw)
   in h == "localhost"
        || h == "::1"
        || h == "0:0:0:0:0:0:0:1"
        || "127." `T.isPrefixOf` h

isIpLiteral :: Text -> Bool
isIpLiteral raw =
  let h = stripIpv6Brackets raw
   in isIpv4Literal h || isIpv6Literal h
  where
    isIpv4Literal :: Text -> Bool
    isIpv4Literal t =
      case T.splitOn "." t of
        [a, b, c, d] -> all isValidOctet [a, b, c, d]
        _ -> False

    isValidOctet :: Text -> Bool
    isValidOctet seg =
      not (T.null seg)
        && T.length seg <= 3
        && T.all isDigit seg
        && maybe False (\n -> n >= (0 :: Int) && n <= 255) (readMaybe (T.unpack seg))

    isIpv6Literal :: Text -> Bool
    isIpv6Literal t =
      ":" `T.isInfixOf` t
        && T.all (\c -> isHexDigit c || c == ':' || c == '.') t

-- | Parse an endpoint locator ("9222", ":9222", "192.168.1.20:9222",
-- "host-b.lan:9222", "[::1]:9222") into (Maybe host, port).
parseEndpointLocator :: Text -> Maybe (Maybe Text, Int)
parseEndpointLocator raw =
  let s = T.strip raw
   in if T.null s
        then Nothing
        else case readMaybe (T.unpack s) :: Maybe Int of
          Just p | isValidPort p -> Just (Nothing, p)
          _ ->
            case T.stripPrefix ":" s of
              Just pTxt -> do
                p <- readMaybe (T.unpack pTxt)
                if isValidPort p then Just (Nothing, p) else Nothing
              Nothing
                | "[" `T.isPrefixOf` s -> do
                    let (bracketHost, rest) = T.breakOn "]" s
                    afterBracket <- T.stripPrefix "]" rest
                    portTxt <- T.stripPrefix ":" afterBracket
                    p <- readMaybe (T.unpack portTxt)
                    let inner = T.drop 1 bracketHost
                    if not (T.null inner) && isValidPort p
                      then Just (Just inner, p)
                      else Nothing
                | otherwise ->
                    let (hostPart, colonPort) = T.breakOnEnd ":" s
                     in if T.null hostPart || T.null colonPort
                          then Nothing
                          else do
                            let h = T.dropEnd 1 hostPart
                            p <- readMaybe (T.unpack colonPort)
                            if not (T.null h) && not (":" `T.isInfixOf` h) && isValidPort p
                              then Just (Just h, p)
                              else Nothing
  where
    isValidPort p = p > 0 && p <= 65535

-- | Resolve a CDP host for HTTP /json/* and WebSocket dialing.
-- Chromium's DevToolsHttpHandler rejects HTTP requests whose Host header is a
-- DNS domain name rather than an IP literal or "localhost". Resolving remote
-- DNS names to their numeric IP satisfies Chromium's DNS-rebinding guard.
resolveCdpDialHost :: Text -> Int -> IO (Either CdpError Text)
resolveCdpDialHost rawHost port = do
  let clean = stripIpv6Brackets rawHost
  if T.null clean
    then pure $ Right "127.0.0.1"
    else
      if T.toLower clean == "localhost" || isIpLiteral clean
        then pure $ Right clean
        else do
          let hints = Sock.defaultHints {Sock.addrSocketType = Sock.Stream}
          eiInfos <-
            Cexc.try (Sock.getAddrInfo (Just hints) (Just (T.unpack clean)) (Just (show port))) ::
              IO (Either Cexc.SomeException [Sock.AddrInfo])
          case eiInfos of
            Left ex ->
              pure . Left . CdpHttpError $
                "Failed resolving CDP host " <> rawHost <> ": " <> T.pack (show ex)
            Right [] ->
              pure . Left . CdpHttpError $
                "No DNS address records found for CDP host " <> rawHost
            Right infos -> do
              let preferred =
                    fromMaybe
                      (head infos)
                      (listToMaybe [i | i <- infos, Sock.addrFamily i == Sock.AF_INET])
              mbNumeric <- sockAddrNumericHost (Sock.addrAddress preferred)
              case mbNumeric of
                Just ipTxt -> pure $ Right ipTxt
                Nothing -> pure $ Right clean

shouldRewriteWsUrl :: BrowserConfig -> Text -> Text -> Bool
shouldRewriteWsUrl cfg dialHost rawWsUrl =
  case cfg.rewriteWsEndpointBC of
    Just explicit -> explicit
    Nothing ->
      not (isLoopbackHost cfg.cdpHostBC)
        || not (isLoopbackHost dialHost)
        || case extractWsHost rawWsUrl of
          Just wsHost -> isLoopbackHost wsHost && not (isLoopbackHost dialHost)
          Nothing -> False
  where
    extractWsHost u = do
      uri <- parseURI (T.unpack u)
      auth <- uriAuthority uri
      pure (T.pack (uriRegName auth))

-- | Normalize webSocketDebuggerUrl returned by a remote or proxied Chromium
-- instance so WebSocket connections route through the configured CDP endpoint.
rewriteWsDebuggerUrl :: BrowserConfig -> Text -> Text -> Text
rewriteWsDebuggerUrl cfg dialHost rawWsUrl
  | not (shouldRewriteWsUrl cfg dialHost rawWsUrl) = rawWsUrl
  | otherwise =
      case parseURI (T.unpack rawWsUrl) of
        Nothing -> rawWsUrl
        Just uri ->
          let newAuth =
                URIAuth
                  { uriUserInfo = ""
                  , uriRegName = T.unpack (formatUrlHost dialHost)
                  , uriPort = ":" <> show cfg.cdpPortBC
                  }
              updated = uri {uriAuthority = Just newAuth}
           in T.pack (uriToString id updated "")

-- | Query the OS kernel routing table (via a non-transmitting UDP connect) to
-- discover Host_A's local source IP address facing Host_B.
detectOutboundLocalIp :: Text -> Int -> IO (Maybe Text)
detectOutboundLocalIp remoteHost remotePort = do
  let clean = stripIpv6Brackets remoteHost
      hints = Sock.defaultHints {Sock.addrSocketType = Sock.Datagram}
  eiInfos <-
    Cexc.try (Sock.getAddrInfo (Just hints) (Just (T.unpack clean)) (Just (show (max 1 remotePort)))) ::
      IO (Either Cexc.SomeException [Sock.AddrInfo])
  case eiInfos of
    Left _ -> pure Nothing
    Right [] -> pure Nothing
    Right infos -> do
      let ai =
            fromMaybe
              (head infos)
              (listToMaybe [i | i <- infos, Sock.addrFamily i == Sock.AF_INET])
      eiLocal <-
        Cexc.try $
          Cexc.bracket
            (Sock.socket (Sock.addrFamily ai) Sock.Datagram (Sock.addrProtocol ai))
            Sock.close
            ( \sock -> do
                Sock.connect sock (Sock.addrAddress ai)
                Sock.getSocketName sock >>= sockAddrNumericHost
            ) ::
          IO (Either Cexc.SomeException (Maybe Text))
      pure $ case eiLocal of
        Right (Just ip)
          | not (T.null ip) && ip /= "0.0.0.0" && ip /= "::" -> Just ip
        _ -> Nothing

sockAddrNumericHost :: Sock.SockAddr -> IO (Maybe Text)
sockAddrNumericHost addr = do
  eiName <-
    Cexc.try (Sock.getNameInfo [Sock.NI_NUMERICHOST] True False addr) ::
      IO (Either Cexc.SomeException (Maybe String, Maybe String))
  pure $ case eiName of
    Right (Just hostStr, _) ->
      let clean = fst (T.breakOn "%" (T.pack hostStr))
       in if T.null clean then Nothing else Just clean
    _ -> Nothing

-- | Determine how Host_A's embedded qualification fixture server should bind
-- locally and what callback hostname/IP it should advertise to Chromium on Host_B.
planFixtureEndpoint :: BrowserConfig -> IO (Either Text FixturePlan)
planFixtureEndpoint cfg = do
  let reqPort = maybe 0 (max 0) cfg.fixturePortBC
  eiAdvHost <-
    case cfg.fixtureHostBC of
      Just explicit | not (T.null (T.strip explicit)) ->
        pure $ Right (stripIpv6Brackets (T.strip explicit))
      _
        | isLoopbackHost cfg.cdpHostBC ->
            pure $ Right "127.0.0.1"
        | otherwise -> do
            mbDetected <- detectOutboundLocalIp cfg.cdpHostBC cfg.cdpPortBC
            case mbDetected of
              Just localIp -> pure $ Right localIp
              Nothing ->
                pure . Left $
                  "Unable to auto-detect Host_A outbound IP toward remote Chromium host "
                    <> cfg.cdpHostBC
                    <> ". Specify --fixture-host <HOST_A_IP> or set browser.fixtureHost in config.yaml."
  pure $ do
    advHost <- eiAdvHost
    let bindHost =
          case cfg.fixtureBindHostBC of
            Just explicitBind | not (T.null (T.strip explicitBind)) ->
              stripIpv6Brackets (T.strip explicitBind)
            _
              | isLoopbackHost advHost -> "127.0.0.1"
              | ":" `T.isInfixOf` advHost -> "::"
              | otherwise -> "0.0.0.0"
    Right
      FixturePlan
        { fpBindHost = bindHost
        , fpAdvertisedHost = advHost
        , fpRequestedPort = reqPort
        }
