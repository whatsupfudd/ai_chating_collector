{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Infra.Ops.Alerts
  ( AlertState (..)
  , AlertDecision (..)
  , newAlertState
  , shouldEmitAlert
  , notifyAuthAlert
  , clearAccountAlerts
  ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar)
import qualified Control.Exception as Cexc
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import System.Process (callProcess)

data AlertDecision
  = AlertEmit
  | AlertSuppressedCooldown
  deriving stock (Eq, Show)

newtype AlertState = AlertState
  { asLastSentVar :: TVar (Map (Int64, Text) UTCTime)
  }

newAlertState :: IO AlertState
newAlertState = AlertState <$> newTVarIO Map.empty

-- | Pure cooldown gate preventing repeated alert floods when an account stays
-- in @auth_required@ or repeated failure state.
shouldEmitAlert ::
  Int -> -- cooldown seconds
  UTCTime ->
  (Int64, Text) ->
  Map (Int64, Text) UTCTime ->
  AlertDecision
shouldEmitAlert cooldownSec now key sentMap =
  case Map.lookup key sentMap of
    Nothing -> AlertEmit
    Just lastSent
      | diffUTCTime now lastSent >= fromIntegral (max 0 cooldownSec) -> AlertEmit
      | otherwise -> AlertSuppressedCooldown

-- | Dispatch an optional external alert command (configured via @ops.alertCmd@)
-- with arguments @[vendorSlug, accountLabel, reason]@ subject to cooldown.
notifyAuthAlert ::
  AlertState ->
  Maybe FilePath ->
  Int ->
  Int64 ->
  Text ->
  Text ->
  Text ->
  IO AlertDecision
notifyAuthAlert _ Nothing _ _ _ _ _ = pure AlertSuppressedCooldown
notifyAuthAlert state (Just alertCmd) cooldownSec accountUid vendorTxt labelTxt reasonTxt = do
  now <- getCurrentTime
  let key = (accountUid, reasonTxt)
  decision <- atomically $ do
    sentMap <- readTVar state.asLastSentVar
    case shouldEmitAlert cooldownSec now key sentMap of
      AlertSuppressedCooldown -> pure AlertSuppressedCooldown
      AlertEmit -> do
        modifyTVar' state.asLastSentVar (Map.insert key now)
        pure AlertEmit
  case decision of
    AlertSuppressedCooldown -> pure AlertSuppressedCooldown
    AlertEmit -> do
      eiRun <-
        Cexc.try (callProcess alertCmd [T.unpack vendorTxt, T.unpack labelTxt, T.unpack reasonTxt]) ::
          IO (Either Cexc.SomeException ())
      case eiRun of
        Left ex ->
          putStrLn $ "@[Alerts] alert command failed (" <> alertCmd <> "): " <> show ex
        Right () -> pure ()
      pure AlertEmit

clearAccountAlerts :: AlertState -> Int64 -> IO ()
clearAccountAlerts state accountUid =
  atomically $
    modifyTVar' state.asLastSentVar (Map.filterWithKey (\(uid, _) _ -> uid /= accountUid))
