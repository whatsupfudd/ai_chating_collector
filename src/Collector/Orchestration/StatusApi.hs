{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TypeOperators #-}

module Collector.Orchestration.StatusApi
  ( HealthDto (..)
  , AccountStatusDto (..)
  , ResumeResponseDto (..)
  , StatusApi
  , StatusBackend (..)
  , statusApiProxy
  , mkStatusApp
  , pgStatusBackend
  , withStatusServer
  ) where

import Collector.Core.Model
  ( AccountAuthState (..)
  , ChatAccountRow (..)
  , accountAuthStateToText
  )
import Collector.Core.Types (vendorSlug)
import Collector.Infra.Ops.Alerts (AlertState, clearAccountAlerts)
import Collector.Infra.Store.AccountRepo
  ( listAccounts
  , resetAccountAuth
  , resolveAccountSelector
  )
import Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)
import Collector.Infra.Store.Types (StoreError (..), renderStoreError)
import Collector.Orchestration.DaemonLoop (DaemonHandle (..))
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (atomically, readTVar)
import Control.Monad.IO.Class (liftIO)
import qualified DB.Opers as Dbo
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import Data.Version (showVersion)
import GHC.Generics (Generic)
import Hasql.Pool (Pool, use)
import HttpSup.CorsPolicy (CORSConfig, setCorsPolicy)
import Network.Wai (Application)
import qualified Network.Wai.Handler.Warp as Warp
import Paths_collector (version)
import S3.Types (S3Conn)
import Servant

data HealthDto = HealthDto
  { hdStatus :: Text
  , hdVersion :: Text
  , hdUptimeSec :: Int
  , hdSchemaReady :: Bool
  , hdS3Configured :: Bool
  , hdCompletedCycles :: Int
  , hdAccountCount :: Int
  , hdAuthRequiredCount :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data AccountStatusDto = AccountStatusDto
  { asdEid :: Text
  , asdVendor :: Text
  , asdLabel :: Text
  , asdProfileLocator :: Text
  , asdEnabled :: Bool
  , asdAuthStatus :: Text
  , asdPollIntervalSec :: Int
  , asdLastPolledAt :: Maybe UTCTime
  , asdLastSucceededAt :: Maybe UTCTime
  , asdLastError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data ResumeResponseDto = ResumeResponseDto
  { rrdResumed :: Bool
  , rrdAccount :: AccountStatusDto
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

type StatusApi =
  "health" :> Get '[JSON] HealthDto
    :<|> "accounts" :> "status" :> Get '[JSON] [AccountStatusDto]
    :<|> "accounts" :> Capture "selector" Text :> "resume" :> Post '[JSON] ResumeResponseDto

statusApiProxy :: Proxy StatusApi
statusApiProxy = Proxy

-- | Injectable backend interface so Wd06 can contract-test HTTP routes offline
-- while production binds directly to PostgreSQL + DaemonHandle + AlertState.
data StatusBackend = StatusBackend
  { sbGetHealth :: IO HealthDto
  , sbListAccounts :: IO (Either StoreError [AccountStatusDto])
  , sbResumeAccount :: Text -> IO (Either StoreError AccountStatusDto)
  }

accountRowToDto :: ChatAccountRow -> AccountStatusDto
accountRowToDto r =
  AccountStatusDto
    { asdEid = UUID.toText r.carEid
    , asdVendor = vendorSlug r.carVendor
    , asdLabel = r.carLabel
    , asdProfileLocator = r.carProfileLocator
    , asdEnabled = r.carEnabled
    , asdAuthStatus = accountAuthStateToText r.carAuthStatus
    , asdPollIntervalSec = fromIntegral r.carPollIntervalSec
    , asdLastPolledAt = r.carLastPolledAt
    , asdLastSucceededAt = r.carLastSucceededAt
    , asdLastError = r.carLastError
    }

pgStatusBackend ::
  UTCTime ->
  DaemonHandle ->
  Pool ->
  Maybe S3Conn ->
  AlertState ->
  StatusBackend
pgStatusBackend startedAt handle pool mbS3Conn alertState =
  StatusBackend
    { sbGetHealth = do
        now <- getCurrentTime
        cycles <- atomically (readTVar handle.completedCyclesVarDH)
        eiSnap <- use pool Dbo.inspectChatCatalog
        let schemaOk =
              case eiSnap of
                Right snap -> null (verifyCatalogSnapshot snap)
                Left _ -> False
        eiAccts <- listAccounts pool
        let (acctCnt, authReqCnt) =
              case eiAccts of
                Right rows ->
                  ( length rows
                  , length [a | a <- rows, a.carAuthStatus == AcctAuthRequired]
                  )
                Left _ -> (0, 0)
            stLabel
              | not schemaOk = "degraded"
              | authReqCnt > 0 = "attention_required"
              | otherwise = "ok"
        pure
          HealthDto
            { hdStatus = stLabel
            , hdVersion = T.pack (showVersion version)
            , hdUptimeSec = max 0 (round (diffUTCTime now startedAt))
            , hdSchemaReady = schemaOk
            , hdS3Configured = isJust mbS3Conn
            , hdCompletedCycles = cycles
            , hdAccountCount = acctCnt
            , hdAuthRequiredCount = authReqCnt
            }
    , sbListAccounts =
        fmap (map accountRowToDto) <$> listAccounts pool
    , sbResumeAccount = \sel -> do
        eiRow <- resolveAccountSelector pool sel
        case eiRow of
          Left err -> pure (Left err)
          Right row -> do
            eiUpdated <- resetAccountAuth pool row.carUid
            case eiUpdated of
              Left err -> pure (Left err)
              Right updated -> do
                clearAccountAlerts alertState row.carUid
                pure (Right (accountRowToDto updated))
    }

mkStatusApp :: Maybe CORSConfig -> StatusBackend -> Application
mkStatusApp mbCors backend =
  let baseApp = serve statusApiProxy (server backend)
   in case mbCors of
        Nothing -> baseApp
        Just corsCfg -> setCorsPolicy corsCfg baseApp
  where
    server :: StatusBackend -> Server StatusApi
    server b =
      liftIO b.sbGetHealth
        :<|> listHandler b
        :<|> resumeHandler b

    listHandler :: StatusBackend -> Handler [AccountStatusDto]
    listHandler b = do
      eiRows <- liftIO b.sbListAccounts
      case eiRows of
        Right dtos -> pure dtos
        Left err -> throwError (storeErrToServant err)

    resumeHandler :: StatusBackend -> Text -> Handler ResumeResponseDto
    resumeHandler b sel = do
      eiDto <- liftIO (b.sbResumeAccount sel)
      case eiDto of
        Right dto -> pure ResumeResponseDto {rrdResumed = True, rrdAccount = dto}
        Left err -> throwError (storeErrToServant err)

storeErrToServant :: StoreError -> ServerError
storeErrToServant err =
  let bodyLbs = BL.fromStrict (TE.encodeUtf8 (renderStoreError err))
   in case err of
        StoreNotFound _ -> err404 {errBody = bodyLbs}
        StoreValidationError _ -> err400 {errBody = bodyLbs}
        StoreConflict _ -> err409 {errBody = bodyLbs}
        _ -> err500 {errBody = bodyLbs}

-- | Run the local Status & Control HTTP API concurrently with an inner IO action.
withStatusServer ::
  Int ->
  Maybe CORSConfig ->
  StatusBackend ->
  IO a ->
  IO a
withStatusServer port mbCors backend action = do
  putStrLn $ "@[StatusApi] listening on http://127.0.0.1:" <> show port <> " (/health, /accounts/status, POST /accounts/:sel/resume)"
  let settings = Warp.setPort port (Warp.setHost "127.0.0.1" Warp.defaultSettings)
      app = mkStatusApp mbCors backend
  withAsync (Warp.runSettings settings app) $ \_ ->
    action
