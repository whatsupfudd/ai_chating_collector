{-# LANGUAGE ScopedTypeVariables #-}

module Commands.QualifyOps
  ( qualifyOpsCmd
  ) where

import Collector.Core.Model
  ( AccountAuthState (..)
  , ChatAccountRow (..)
  , ChatAccountSpec (..)
  )
import Collector.Core.Types (VendorId (..))
import Collector.Infra.Ops.Alerts (newAlertState)
import Collector.Infra.Store.AccountRepo
  ( deleteAccount
  , getAccountByUid
  , listDueAccounts
  , recordAccountPollFailure
  , upsertAccount
  )
import Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)
import Collector.Infra.Store.Types (StoreError, renderStoreError)
import Collector.Orchestration.DaemonLoop (newDaemonHandle)
import Collector.Orchestration.StatusApi
  ( AccountStatusDto (..)
  , HealthDto (..)
  , ResumeResponseDto (..)
  , mkStatusApp
  , pgStatusBackend
  )
import qualified Control.Exception as Cexc
import Control.Monad (unless, when)
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import qualified DB.Opers as Dbo
import Data.Aeson (eitherDecode, object, (.=))
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (addUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID4
import Hasql.Pool (Pool, use)
import Network.HTTP.Client
  ( Request (..)
  , defaultManagerSettings
  , httpLbs
  , newManager
  , parseRequest
  , responseBody
  , responseStatus
  )
import Network.HTTP.Types.Status (statusCode)
import qualified Network.Wai.Handler.Warp as Warp
import Options.Cli (QualifyOpsCliOpts (..))
import qualified Options.Runtime as Rto
import qualified S3.S3Ops as S3Ops
import S3.Types (S3Conn)
import System.Directory (doesFileExist)
import System.Exit (exitFailure)

qualifyOpsCmd :: QualifyOpsCliOpts -> Rto.RunOptions -> IO ()
qualifyOpsCmd cliOpts rtOpts = do
  putStrLn "@[qualify-ops] starting COL-WD06 live Status API & auth circuit-breaker qualification..."
  let mbS3Conn = fmap S3Ops.makeS3Conn rtOpts.s3store
  eiResult <-
    Cexc.try $
      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool -> do
        when cliOpts.applySchemaQOO $ do
          let sqlPath = cliOpts.sqlFileQOO
          exists <- doesFileExist sqlPath
          unless exists (failQualify ("SQL DDL file not found: " <> T.pack sqlPath))
          ddlBytes <- BS.readFile sqlPath
          eiDdl <- use pool (Dbo.applyRawDdl ddlBytes)
          case eiDdl of
            Left err -> failQualify ("Failed applying DDL: " <> T.pack (show err))
            Right () -> pure ()

        eiSnap <- use pool Dbo.inspectChatCatalog
        case eiSnap of
          Left err -> failQualify ("Catalog inspection failed: " <> T.pack (show err))
          Right snap ->
            case verifyCatalogSnapshot snap of
              (firstIssue : rest) ->
                failQualify
                  ( "chat.* schema not ready ("
                      <> T.pack (show (1 + length rest))
                      <> " issue(s)); pass --apply-schema. First: "
                      <> firstIssue
                  )
              [] -> pure ()

        runOpsSuite pool mbS3Conn

  case (eiResult :: Either Cexc.SomeException ()) of
    Left ex -> failQualify ("Unhandled qualification exception: " <> T.pack (show ex))
    Right () -> pure ()

runOpsSuite :: Pool -> Maybe S3Conn -> IO ()
runOpsSuite pool mbS3Conn = do
  now <- getCurrentTime
  nonce <- UUID4.nextRandom
  let suffix = T.take 8 (UUID.toText nonce)
      acctSpec =
        ChatAccountSpec
          { casVendor = AnthropicClaude
          , casLabel = "wd06-ops-" <> suffix
          , casProfileLocator = "127.0.0.1:9222"
          , casEntryUrl = "https://claude.ai/new"
          , casWirePattern = Just "/api/organizations"
          , casDomSelector = "main"
          , casPollIntervalSec = 300
          , casTopKRecent = 10
          , casEnabled = True
          , casAccountMeta = object ["suite" .= ("COL-WD06" :: Text)]
          }

  acct <- mustStore (upsertAccount pool acctSpec)
  handle <- newDaemonHandle
  alertState <- newAlertState
  let backend = pgStatusBackend now handle pool mbS3Conn alertState

  Cexc.finally
    ( Warp.testWithApplication (pure (mkStatusApp Nothing backend)) $ \port -> do
        mgr <- newManager defaultManagerSettings
        let baseUrl = "http://127.0.0.1:" <> show port

        -- 1. Simulate Cloudflare Turnstile auth circuit-breaker trip on the account
        mustStore (recordAccountPollFailure pool acct.carUid AcctAuthRequired "cloudflare_turnstile_challenge" now)

        -- 2. Verify GET /health reports attention_required & authRequiredCount >= 1
        hReq <- parseRequest (baseUrl <> "/health")
        hResp <- httpLbs hReq mgr
        assertEq "GET /health status" (statusCode (responseStatus hResp)) 200
        healthDto <-
          case (eitherDecode (responseBody hResp) :: Either String HealthDto) of
            Left err -> failQualify ("Failed decoding /health: " <> T.pack err)
            Right dto -> pure dto
        assertEq "health schemaReady" healthDto.hdSchemaReady True
        assertBool "health authRequiredCount >= 1" (healthDto.hdAuthRequiredCount >= 1)
        assertEq "health status attention_required" healthDto.hdStatus "attention_required"

        -- 3. Verify GET /accounts/status exposes the paused account with lastError
        aReq <- parseRequest (baseUrl <> "/accounts/status")
        aResp <- httpLbs aReq mgr
        assertEq "GET /accounts/status status" (statusCode (responseStatus aResp)) 200
        accts <-
          case (eitherDecode (responseBody aResp) :: Either String [AccountStatusDto]) of
            Left err -> failQualify ("Failed decoding /accounts/status: " <> T.pack err)
            Right xs -> pure xs
        let acctEidTxt = UUID.toText acct.carEid
        case [a | a <- accts, a.asdEid == acctEidTxt] of
          [found] -> assertEq "account status is auth_required" found.asdAuthStatus "auth_required"
          _ -> failQualify ("Account " <> acctEidTxt <> " not found in /accounts/status")

        -- 4. Call POST /accounts/:eid/resume and verify account is unpaused & due again
        rReq0 <- parseRequest (baseUrl <> "/accounts/" <> T.unpack acctEidTxt <> "/resume")
        let rReq = rReq0 {method = "POST"}
        rResp <- httpLbs rReq mgr
        assertEq "POST /accounts/:eid/resume status" (statusCode (responseStatus rResp)) 200
        resumeDto <-
          case (eitherDecode (responseBody rResp) :: Either String ResumeResponseDto) of
            Left err -> failQualify ("Failed decoding /resume: " <> T.pack err)
            Right dto -> pure dto
        assertEq "resume flag" resumeDto.rrdResumed True
        assertEq "resumed authStatus" resumeDto.rrdAccount.asdAuthStatus "unknown"
        assertEq "resumed lastError cleared" resumeDto.rrdAccount.asdLastError Nothing

        dueAfter <- mustStore (listDueAccounts pool (addUTCTime 600 now))
        assertBool "resumed account returned to due list" (any (\a -> a.carUid == acct.carUid) dueAfter)
    )
    ( do
        _ <- deleteAccount pool acct.carUid
        pure ()
    )

  mbAfter <- mustStore (getAccountByUid pool acct.carUid)
  case mbAfter of
    Just _ -> failQualify "Temporary ops qualification account still exists after cleanup"
    Nothing ->
      putStrLn
        "@[qualify-ops] QUALIFICATION PASSED (COL-WD06): Status API (/health, /accounts/status, POST /accounts/:eid/resume), auth circuit-breaker detection, and live resume workflow verified."

mustStore :: IO (Either StoreError a) -> IO a
mustStore act = do
  ei <- act
  case ei of
    Left err -> failQualify (renderStoreError err)
    Right v -> pure v

assertEq :: (Eq a, Show a) => Text -> a -> a -> IO ()
assertEq label actual expected =
  unless (actual == expected) $
    failQualify
      ( "Assertion failed ("
          <> label
          <> "): expected "
          <> T.pack (show expected)
          <> ", got "
          <> T.pack (show actual)
      )

assertBool :: Text -> Bool -> IO ()
assertBool label cond =
  unless cond $
    failQualify ("Assertion failed: " <> label)

failQualify :: Text -> IO a
failQualify msg = do
  putStrLn $ "@[qualify-ops] QUALIFICATION FAILED: " <> T.unpack msg
  exitFailure
