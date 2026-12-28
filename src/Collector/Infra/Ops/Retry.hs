{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Collector.Infra.Ops.Retry
  ( RetryPolicy (..)
  , defaultRetryPolicy
  , computeBackoffMs
  , retryWithBackoff
  ) where

import Control.Concurrent (threadDelay)

data RetryPolicy = RetryPolicy
  { rpMaxAttempts :: Int
  , rpBaseDelayMs :: Int
  , rpMaxDelayMs :: Int
  }
  deriving stock (Eq, Show)

defaultRetryPolicy :: RetryPolicy
defaultRetryPolicy =
  RetryPolicy
    { rpMaxAttempts = 4
    , rpBaseDelayMs = 1000
    , rpMaxDelayMs = 30000
    }

-- | Compute bounded exponential backoff in milliseconds for 1-based retry
-- attempt @attemptIdx@ (1 -> base, 2 -> 2*base, 3 -> 4*base, capped at max).
computeBackoffMs :: RetryPolicy -> Int -> Int
computeBackoffMs pol attemptIdx =
  let baseMs = max 1 pol.rpBaseDelayMs
      capMs = max baseMs pol.rpMaxDelayMs
      shiftExp = max 0 (min 20 (attemptIdx - 1))
      scaled = baseMs * (2 ^ shiftExp)
   in min capMs scaled


-- | Execute @action@ up to @rpMaxAttempts@ times while @shouldRetry err@ holds,
-- sleeping via @sleepFn@ (in milliseconds) between failed attempts.
retryWithBackoff :: forall e a. RetryPolicy -> (e -> Bool) -> (Int -> IO ()) -> IO (Either e a)
    -> IO (Either e a)
retryWithBackoff pol shouldRetry sleepFn action =
  aRetry 1
  where
    maxAtt = max 1 pol.rpMaxAttempts

    aRetry :: Int -> IO (Either e a)
    aRetry attempt = do
      res <- action
      case res of
        Right val -> pure (Right val)
        Left err
          | attempt >= maxAtt || not (shouldRetry err) -> pure (Left err)
          | otherwise -> do
              sleepFn (computeBackoffMs pol attempt)
              aRetry (attempt + 1)


-- | Convenience IO sleep in milliseconds.
_sleepMs :: Int -> IO ()
_sleepMs ms = threadDelay (max 0 ms * 1000)
