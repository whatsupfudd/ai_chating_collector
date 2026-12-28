{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Infra.Ops.BrowserHealth
  ( LockCleanupResult (..)
  , MemoryWatchdogVerdict (..)
  , parseProcStatusRssKb
  , readProcessRssMb
  , evaluateMemoryWatchdog
  , isOperatorLockPresent
  , cleanStaleSingletonLocks
  ) where

import qualified Control.Exception as Cexc
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist, pathIsSymbolicLink, removeFile)
import System.FilePath ((</>))
import Text.Read (readMaybe)

data LockCleanupResult = LockCleanupResult
  { lcrRemoved :: [FilePath]
  , lcrErrors :: [(FilePath, Text)]
  }
  deriving stock (Eq, Show)

data MemoryWatchdogVerdict
  = MemoryWithinBudget Int Int
  | MemoryExceededRestartAllowed Int Int
  | MemoryExceededDeferredOperatorActive Int Int
  deriving stock (Eq, Show)

-- | Parse the @VmRSS:@ kilobyte figure from Linux @/proc/<pid>/status@.
parseProcStatusRssKb :: Text -> Maybe Int
parseProcStatusRssKb content =
  case mapMaybe parseLine (T.lines content) of
    (kb : _) -> Just kb
    [] -> Nothing
  where
    parseLine :: Text -> Maybe Int
    parseLine ln = do
      rest <- T.stripPrefix "VmRSS:" ln
      case T.words rest of
        (numTxt : _) -> readMaybe (T.unpack numTxt)
        [] -> Nothing

-- | Read resident set size in MiB for a Linux PID from @/proc/<pid>/status@.
readProcessRssMb :: Int -> IO (Maybe Int)
readProcessRssMb pid = do
  let statusPath = "/proc/" <> show pid <> "/status"
  eiTxt <- Cexc.try (TIO.readFile statusPath) :: IO (Either Cexc.SomeException Text)
  pure $ case eiTxt of
    Left _ -> Nothing
    Right txt -> fmap (`div` 1024) (parseProcStatusRssKb txt)

-- | Decide whether a Chromium process exceeding @limitMb@ should be recycled
-- between poll cycles, deferring automatically if an operator lock file exists
-- (e.g. an active Xpra session solving a Cloudflare challenge).
evaluateMemoryWatchdog :: Int -> Int -> Bool -> MemoryWatchdogVerdict
evaluateMemoryWatchdog currentRssMb limitMb operatorActive
  | currentRssMb <= limitMb = MemoryWithinBudget currentRssMb limitMb
  | operatorActive = MemoryExceededDeferredOperatorActive currentRssMb limitMb
  | otherwise = MemoryExceededRestartAllowed currentRssMb limitMb

isOperatorLockPresent :: Maybe FilePath -> IO Bool
isOperatorLockPresent Nothing = pure False
isOperatorLockPresent (Just fp) = doesFileExist fp

-- | Remove stale Chromium @SingletonLock@, @SingletonCookie@, and
-- @SingletonSocket@ artifacts inside a @--user-data-dir@ after an unclean host
-- reboot so headed Chromium starts cleanly under systemd.
cleanStaleSingletonLocks :: FilePath -> IO LockCleanupResult
cleanStaleSingletonLocks profileDir = do
  let lockFiles =
        [ profileDir </> "SingletonLock"
        , profileDir </> "SingletonCookie"
        , profileDir </> "SingletonSocket"
        ]
  go lockFiles [] []
  where
    go [] removed errs =
      pure LockCleanupResult {lcrRemoved = reverse removed, lcrErrors = reverse errs}
    go (fp : rest) removed errs = do
      present <- isFileOrSymlink fp
      if not present
        then go rest removed errs
        else do
          eiDel <- Cexc.try (removeFile fp) :: IO (Either Cexc.SomeException ())
          case eiDel of
            Right () -> go rest (fp : removed) errs
            Left ex -> go rest removed ((fp, T.pack (show ex)) : errs)

    isFileOrSymlink :: FilePath -> IO Bool
    isFileOrSymlink fp = do
      exFile <- doesFileExist fp
      if exFile
        then pure True
        else do
          eiSym <- Cexc.try (pathIsSymbolicLink fp) :: IO (Either Cexc.SomeException Bool)
          pure $ case eiSym of
            Right True -> True
            _ -> False
