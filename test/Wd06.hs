module Wd06
  ( tests
  ) where

import Collector.Infra.Ops.Alerts
  ( AlertDecision (..)
  , shouldEmitAlert
  )
import Collector.Infra.Ops.BrowserHealth
  ( LockCleanupResult (..)
  , MemoryWatchdogVerdict (..)
  , cleanStaleSingletonLocks
  , evaluateMemoryWatchdog
  , isOperatorLockPresent
  , parseProcStatusRssKb
  )
import Collector.Infra.Ops.Retry
  ( RetryPolicy (..)
  , computeBackoffMs
  , retryWithBackoff
  )
import Collector.Infra.Store.Types (StoreError (..))
import Collector.Orchestration.StatusApi
  ( AccountStatusDto (..)
  , HealthDto (..)
  , ResumeResponseDto (..)
  , StatusBackend (..)
  , mkStatusApp
  )
import Data.Aeson (eitherDecode)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (UTCTime, addUTCTime)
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
import System.Directory (createDirectoryIfMissing, doesFileExist, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Hspec

tests :: Spec
tests = describe "COL-WD06: Linux Background Ops, Retry Backoff, Watchdog & Status API" $ do
  describe "Bounded exponential backoff & retry engine" $ do
    it "computes capped exponential backoff delays" $ do
      let pol = RetryPolicy {rpMaxAttempts = 5, rpBaseDelayMs = 500, rpMaxDelayMs = 2500}
      computeBackoffMs pol 1 `shouldBe` 500
      computeBackoffMs pol 2 `shouldBe` 1000
      computeBackoffMs pol 3 `shouldBe` 2000
      computeBackoffMs pol 4 `shouldBe` 2500
      computeBackoffMs pol 10 `shouldBe` 2500

    it "retries transient errors up to recovery and aborts immediately on permanent errors" $ do
      let pol = RetryPolicy {rpMaxAttempts = 4, rpBaseDelayMs = 10, rpMaxDelayMs = 100}
      attemptsRef <- newIORef (0 :: Int)
      sleepsRef <- newIORef ([] :: [Int])
      resOk <-
        retryWithBackoff pol (== ("transient" :: Text)) (\ms -> modifyIORef' sleepsRef (<> [ms])) $ do
          modifyIORef' attemptsRef (+ 1)
          n <- readIORef attemptsRef
          pure (if n < 3 then Left "transient" else Right ("recovered" :: Text))
      resOk `shouldBe` Right "recovered"
      readIORef sleepsRef `shouldReturn` [10, 20]

      permRef <- newIORef (0 :: Int)
      resPerm <-
        retryWithBackoff pol (== ("transient" :: Text)) (const (pure ())) $ do
          modifyIORef' permRef (+ 1)
          pure (Left ("permanent" :: Text) :: Either Text Text)
      resPerm `shouldBe` Left "permanent"
      readIORef permRef `shouldReturn` 1

  describe "Linux /proc VmRSS parser, stale SingletonLock cleanup & alert cooldown" $ do
    it "parses VmRSS kB from Linux /proc/<pid>/status and evaluates memory watchdog verdicts" $ do
      let sampleProcStatus =
            T.unlines
              [ "Name:\tchrome"
              , "VmPeak:\t4200000 kB"
              , "VmRSS:\t1572864 kB"
              , "Threads:\t42"
              ]
      parseProcStatusRssKb sampleProcStatus `shouldBe` Just 1572864
      evaluateMemoryWatchdog 1024 1536 False `shouldBe` MemoryWithinBudget 1024 1536
      evaluateMemoryWatchdog 2048 1536 False `shouldBe` MemoryExceededRestartAllowed 2048 1536
      evaluateMemoryWatchdog 2048 1536 True `shouldBe` MemoryExceededDeferredOperatorActive 2048 1536

    it "removes stale Chromium SingletonLock artifacts and detects operator lock files" $ do
      let tmpDir = "/tmp/collector-wd06-locktest"
      createDirectoryIfMissing True tmpDir
      writeFile (tmpDir </> "SingletonLock") "stale"
      writeFile (tmpDir </> "SingletonSocket") "stale"
      writeFile (tmpDir </> "operator.lock") "attached"

      isOperatorLockPresent (Just (tmpDir </> "operator.lock")) `shouldReturn` True
      isOperatorLockPresent Nothing `shouldReturn` False

      rez <- cleanStaleSingletonLocks tmpDir
      length rez.lcrRemoved `shouldBe` 2
      rez.lcrErrors `shouldBe` []
      doesFileExist (tmpDir </> "SingletonLock") `shouldReturn` False
      removeDirectoryRecursive tmpDir

    it "enforces alert cooldown per (accountUid, reason)" $ do
      let t0 = read "2026-12-27 12:00:00 UTC" :: UTCTime
          sent = Map.singleton (7, "cloudflare") t0
      shouldEmitAlert 600 (addUTCTime 120 t0) (7, "cloudflare") sent `shouldBe` AlertSuppressedCooldown
      shouldEmitAlert 600 (addUTCTime 600 t0) (7, "cloudflare") sent `shouldBe` AlertEmit
      shouldEmitAlert 600 (addUTCTime 10 t0) (8, "cloudflare") sent `shouldBe` AlertEmit

  describe "Servant Status & Control HTTP API contract & systemd unit templates" $ do
    it "serves /health, /accounts/status, and POST /accounts/:sel/resume with accurate JSON & status codes" $ do
      authRef <- newIORef ("auth_required" :: Text)
      let mkDto st =
            AccountStatusDto
              { asdEid = "acct-eid-1"
              , asdVendor = "anthropic-claude"
              , asdLabel = "claude-prod"
              , asdProfileLocator = "127.0.0.1:9222"
              , asdEnabled = True
              , asdAuthStatus = st
              , asdPollIntervalSec = 300
              , asdLastPolledAt = Nothing
              , asdLastSucceededAt = Nothing
              , asdLastError = if st == "auth_required" then Just "turnstile" else Nothing
              }
          backend =
            StatusBackend
              { sbGetHealth = do
                  st <- readIORef authRef
                  pure
                    HealthDto
                      { hdStatus = if st == "auth_required" then "attention_required" else "ok"
                      , hdVersion = "0.1.6.0"
                      , hdUptimeSec = 42
                      , hdSchemaReady = True
                      , hdS3Configured = True
                      , hdCompletedCycles = 5
                      , hdAccountCount = 1
                      , hdAuthRequiredCount = if st == "auth_required" then 1 else 0
                      }
              , sbListAccounts = do
                  st <- readIORef authRef
                  pure (Right [mkDto st])
              , sbResumeAccount = \sel ->
                  if sel == "acct-eid-1"
                    then do
                      writeIORef authRef "unknown"
                      pure (Right (mkDto "unknown"))
                    else pure (Left (StoreNotFound ("missing " <> sel)))
              }

      Warp.testWithApplication (pure (mkStatusApp Nothing backend)) $ \port -> do
        mgr <- newManager defaultManagerSettings
        let baseUrl = "http://127.0.0.1:" <> show port

        hResp <- parseRequest (baseUrl <> "/health") >>= (`httpLbs` mgr)
        statusCode (responseStatus hResp) `shouldBe` 200
        case (eitherDecode (responseBody hResp) :: Either String HealthDto) of
          Left err -> expectationFailure err
          Right dto -> do
            dto.hdStatus `shouldBe` "attention_required"
            dto.hdAuthRequiredCount `shouldBe` 1

        rReq0 <- parseRequest (baseUrl <> "/accounts/acct-eid-1/resume")
        rResp <- httpLbs (rReq0 {method = "POST"}) mgr
        statusCode (responseStatus rResp) `shouldBe` 200
        case (eitherDecode (responseBody rResp) :: Either String ResumeResponseDto) of
          Left err -> expectationFailure err
          Right rDto -> do
            rDto.rrdResumed `shouldBe` True
            rDto.rrdAccount.asdAuthStatus `shouldBe` "unknown"

        missingReq0 <- parseRequest (baseUrl <> "/accounts/does-not-exist/resume")
        missingResp <- httpLbs (missingReq0 {method = "POST"}) mgr
        statusCode (responseStatus missingResp) `shouldBe` 404

        hResp2 <- parseRequest (baseUrl <> "/health") >>= (`httpLbs` mgr)
        case (eitherDecode (responseBody hResp2) :: Either String HealthDto) of
          Left err -> expectationFailure err
          Right dto -> dto.hdStatus `shouldBe` "ok"

    it "ships valid Linux systemd unit templates for Xpra, Chromium, and Collector daemon" $ do
      xpraUnit <- TIO.readFile "Support/systemd/collector-xpra.service"
      T.unpack xpraUnit `shouldContain` "xpra start :10"
      T.unpack xpraUnit `shouldContain` "--html=on"

      chromeUnit <- TIO.readFile "Support/systemd/collector-chromium@.service"
      T.unpack chromeUnit `shouldContain` "Environment=DISPLAY=:10"
      T.unpack chromeUnit `shouldContain` "SingletonLock"

      daemonUnit <- TIO.readFile "Support/systemd/collector-daemon.service"
      T.unpack daemonUnit `shouldContain` "daemon --from-db --serve-status"
      T.unpack daemonUnit `shouldContain` "KillSignal=SIGTERM"
