{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Infra.Browser.Launcher (withManagedBrowser) where

import Control.Concurrent (threadDelay)
import qualified Control.Exception as Cexc
import Control.Monad (void)

import qualified Data.Text as T

import System.Directory (createDirectoryIfMissing)
import System.Process (ProcessHandle, createProcess, proc, terminateProcess, waitForProcess)
import System.Exit (ExitCode)

import Collector.Core.Config (BrowserConfig (..))
import Collector.Infra.Browser.CdpClient (BrowserVersionInfo (..), getBrowserVersion)
import Collector.Infra.Browser.Endpoint (isLoopbackHost)


-- | Attach to an already-running developer Chromium instance on cdpHost:cdpPort.
-- If unreachable and autoLaunchBC is enabled, spawn Chromium for the duration of
-- the command and terminate it cleanly on exit.
withManagedBrowser :: BrowserConfig -> IO a -> IO a
withManagedBrowser cfg action = do
  eiVer <- getBrowserVersion cfg
  case eiVer of
    Right ver -> do
      putStrLn $
        "@[Browser] attached to existing Chromium ("
          <> T.unpack ver.browserNameBV
          <> ") at "
          <> T.unpack cfg.cdpHostBC
          <> ":"
          <> show cfg.cdpPortBC
      action
    Left _
      | not cfg.autoLaunchBC -> action
      | not (isLoopbackHost cfg.cdpHostBC) -> do
          putStrLn $
            "@[Browser] remote CDP host configured ("
              <> T.unpack cfg.cdpHostBC
              <> ":"
              <> show cfg.cdpPortBC
              <> ") is unreachable; skipping local Chromium auto-launch on Host_A."
          action
      | otherwise -> do
          putStrLn $
            "@[Browser] no listener on port "
              <> show cfg.cdpPortBC
              <> "; auto-launching "
              <> cfg.binaryBC
              <> " (profile: "
              <> cfg.profileDirBC
              <> ")"
          Cexc.bracket (spawnChromium cfg) stopChromium $ \_ -> do
            ready <- waitForCdpReady cfg 50
            if not ready
              then putStrLn "@[Browser] warning: spawned Chromium did not respond within 10s."
              else putStrLn "@[Browser] spawned Chromium CDP endpoint is ready."
            action

spawnChromium :: BrowserConfig -> IO ProcessHandle
spawnChromium cfg = do
  createDirectoryIfMissing True cfg.profileDirBC
  let headlessFlags =
        if cfg.headlessBC
          then ["--headless=new", "--disable-gpu"]
          else []
      args =
        headlessFlags
          <> [ "--remote-debugging-port=" <> show cfg.cdpPortBC
             , "--remote-allow-origins=*"
             , "--user-data-dir=" <> cfg.profileDirBC
             , "--no-first-run"
             , "--no-default-browser-check"
             , "--window-size=1440,900"
             , "about:blank"
             ]
  (_, _, _, ph) <- createProcess (proc cfg.binaryBC args)
  pure ph

stopChromium :: ProcessHandle -> IO ()
stopChromium ph = do
  _ <- Cexc.try (terminateProcess ph) :: IO (Either Cexc.SomeException ())
  void (Cexc.try (waitForProcess ph) :: IO (Either Cexc.SomeException ExitCode))

waitForCdpReady :: BrowserConfig -> Int -> IO Bool
waitForCdpReady cfg retriesLeft
  | retriesLeft <= 0 = pure False
  | otherwise = do
      eiVer <- getBrowserVersion cfg
      case eiVer of
        Right _ -> pure True
        Left _ -> do
          threadDelay 200000
          waitForCdpReady cfg (retriesLeft - 1)
