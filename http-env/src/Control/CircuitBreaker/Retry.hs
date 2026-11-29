{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Retrying an action with a circuit breaker /inside/ the retry loop, so that
-- the breaker counts requests rather than whole retried calls.
--
-- A breaker wrapped around a retry loop counts one failure per logical call, so
-- its failure threshold is spent in units of entire retry budgets. Pair a
-- threshold of five with a policy of six attempts that way and a dead
-- dependency is asked thirty times, with five full backoffs waited out, before
-- anything fails fast. The threshold is meant to be a number of requests,
-- which is what a dependency being hammered counts, so each attempt goes
-- through the breaker individually.
--
-- How many requests one call may make is its own number ('Attempts'), apart
-- from the threshold. Were it the threshold, one request that keeps failing
-- would spend the whole of it on its own retries and open the breaker for
-- every other caller.
--
-- The other half of that is knowing when to stop: a call whose own attempts
-- open the breaker must not retry into it, because the breaker would only
-- reject the attempt. Such a call stops and reports what the dependency
-- actually did, so @'CircuitBreakerErrorOpen'@ keeps meaning what it says --
-- the call was not attempted at all.
--
-- The retry condition is derived from the same classifier the breaker uses: a
-- result worth retrying (a connection failure, a 5xx) is exactly a result that
-- says the dependency is faulty, and every transport here already passed the
-- one predicate to both.
module Control.CircuitBreaker.Retry
  ( retryingWithCircuitBreaker,
    Attempts (..),
    defaultAttempts,
    limitAttempts,
    takingTraffic,
  )
where

import Control.Arrow (left)
import Control.CircuitBreaker
import Control.CircuitBreaker.Numeric (wordToInt)
import Control.FailureBudget (FailureBudgetEnv, recordFailureNow)
import Control.Monad (forM_)
import Control.Monad.IO.Class
import Control.Monad.Logger.CallStack (MonadLogger, logWarn)
import Control.Retry (RetryPolicyM, RetryStatus (..), limitRetries, retrying)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import GHC.Generics (Generic)

-- | Retry an action, running each attempt through the breaker.
--
-- The fault description says which results mean the dependency is faulty, and
-- what about them does. Those are the results that count toward opening the
-- breaker, the results recorded against the failure budget, and the results
-- worth retrying. Passing 'Nothing' for the breaker retries the same way with
-- no breaker in the loop, which then never answers 'CircuitBreakerErrorOpen'.
-- Passing 'Nothing' for the budget records failures nowhere but the log.
--
-- Every faulty attempt is logged at warn with its description, including an
-- attempt that a later one makes up for. The failure budget remembers such a
-- failure and reports its dependency as unwell while enough of them fall
-- within its window, even once calls are succeeding again, so this log line is
-- the only record of what went wrong.
-- Saying whether a result is faulty and saying what went wrong are one
-- function, so that no transport can count a failure without describing it.
-- The description is logged as it stands, so it must already be scrubbed.
--
-- Errors are expected in-band, which is what every transport here hands back
-- ('Network.HTTP.Client.Retry.catchAsHttpException' and servant's 'runClientM'
-- each fold a thrown failure into their error type).
-- A synchronous exception from an attempt therefore means something
-- unforeseen, and it propagates uncounted rather than being recorded as
-- evidence about the dependency. That cannot wedge the breaker: a half-open
-- probe that threw without reporting is re-admitted once it is stale (see
-- 'Control.CircuitBreaker.decide'). Not needing 'MonadUnliftIO' is what lets
-- the servant-client and client-library call paths use this at all.
retryingWithCircuitBreaker ::
  forall m e a.
  (MonadLogger m, MonadIO m) =>
  Maybe CircuitBreakerEnv ->
  Maybe FailureBudgetEnv ->
  RetryPolicyM m ->
  (Either e a -> Maybe String) ->
  (RetryStatus -> m (Either e a)) ->
  m (Either (CircuitBreakerError e) a)
retryingWithCircuitBreaker mBreaker mBudget policy describeFault act =
  let classify :: Either e a -> Outcome
      classify res = case describeFault res of
        Nothing -> OutcomeCircuitShouldStayClosed
        Just _ -> OutcomeCircuitShouldOpen
      loggedAct :: RetryStatus -> m (Either e a)
      loggedAct retryStatus = do
        res <- act retryStatus
        forM_ (describeFault res) $ \fault -> do
          forM_ mBudget recordFailureNow
          logWarn $
            Text.pack $
              unwords $
                concat
                  [ ["Request attempt", show @Int (succ (rsIterNumber retryStatus))],
                    case mBreaker of
                      Nothing -> []
                      Just breaker -> ["to", show @Text (circuitBreakerName breaker)],
                    ["failed:", fault]
                  ]
        pure res
   in case mBreaker of
        -- No breaker in the loop, so nothing stops the policy early and nothing
        -- can answer 'CircuitBreakerErrorOpen': retry exactly the results that
        -- would have counted toward opening one.
        Nothing ->
          left CircuitBreakerErrorUnderlying
            <$> retrying policy (\_ res -> pure (saysFaulty (classify res))) loggedAct
        Just breaker ->
          retrying policy (keepTrying breaker classify) $ \retryStatus ->
            guardCircuitBreaker breaker classify (loggedAct retryStatus)

-- | How many requests one call may make, the first one and its retries
-- together. At least 1.
--
-- At or above a breaker's failure threshold, one request that keeps failing
-- can open the breaker alone.
newtype Attempts = Attempts {unAttempts :: Word}
  deriving (Show, Eq, Generic)

instance Validity Attempts where
  validate = validateAttempts

-- A top-level binding so the 'ListLit' mutation that drops 'genericValidate'
-- can be disabled precisely: a 'Word' is always valid, so dropping it leaves an
-- equivalent validator no test can distinguish.
validateAttempts :: Attempts -> Validation
validateAttempts attempts@(Attempts n) =
  mconcat
    [ genericValidate attempts,
      declare "a call makes at least one request" $ n >= 1
    ]
{-# ANN validateAttempts ("DisableMutation: ListLit" :: String) #-}

-- | Enough to ride out a blip, and fewer than a default breaker's threshold,
-- so that one request cannot open it alone.
defaultAttempts :: Attempts
defaultAttempts = Attempts 4

-- | A retry limit that lets one call make exactly this many requests, and
-- then give up.
--
-- This is the conversion between the two units, which differ by one and are
-- easy to get wrong by hand: 'limitRetries' counts the retries made /after/ the
-- first attempt, where 'Attempts' counts requests.
--
-- Zero attempts would be an invalid 'Attempts'; the subtraction is done in
-- 'Int' so that one cannot wrap the 'Word' into a huge retry budget, and
-- 'limitRetries' makes a negative limit behave as zero does (a single attempt,
-- see its definition).
limitAttempts :: (Monad m) => Attempts -> RetryPolicyM m
limitAttempts (Attempts n) = limitRetries (wordToInt n - 1)

-- | Whether to make another attempt: only for a result that says the
-- dependency is faulty, and only while the breaker is still closed.
--
-- Reading the breaker rather than counting attempts here is what makes the
-- threshold a shared budget: a call arriving when the breaker is one failure
-- from its threshold gets the one attempt that is left, not a fresh budget of
-- its own.
keepTrying ::
  forall m e a.
  (MonadIO m) =>
  CircuitBreakerEnv ->
  (Either e a -> Outcome) ->
  RetryStatus ->
  Either (CircuitBreakerError e) a ->
  m Bool
keepTrying breaker classify _ =
  let again :: Either e a -> m Bool
      again res
        | not (saysFaulty (classify res)) = pure False
        | otherwise = takingTraffic <$> readCircuitBreakerState breaker
   in \case
        -- The breaker rejected this attempt, so nothing was tried, and
        -- retrying would only be rejected again until the cooldown elapses.
        Left CircuitBreakerErrorOpen -> pure False
        Left (CircuitBreakerErrorUnderlying e) -> again (Left e)
        Right a -> again (Right a)

-- | Whether a breaker in this state would admit another attempt.
--
-- Pure, and exported, because one of its answers cannot be reached through
-- 'retryingWithCircuitBreaker': seeing 'CircuitStateHalfOpen' here needs a
-- concurrent caller to open the breaker, the cooldown to elapse, and a third
-- caller to become the probe, all between this call's own attempt recording its
-- outcome and this read. Asking the question of a state directly is how that
-- answer gets asserted at all, which is why 'Control.CircuitBreaker' exposes
-- 'decide' and 'recordOutcome' the same way.
takingTraffic :: CircuitState -> Bool
takingTraffic = \case
  CircuitStateClosed _ -> True
  -- This call's own attempts have opened the breaker (or a concurrent caller's
  -- have): another attempt would be rejected, and that rejection would replace
  -- the dependency's own error with 'CircuitBreakerErrorOpen'.
  CircuitStateOpen _ -> False
  -- A concurrent caller's probe is in flight. Our own failing attempt cannot
  -- leave the breaker here: a probe that fails re-opens it.
  CircuitStateHalfOpen _ -> False

-- | Whether a classified result says the guarded dependency is faulty, which is
-- both what counts toward opening the breaker and what is worth retrying.
saysFaulty :: Outcome -> Bool
saysFaulty = \case
  OutcomeCircuitShouldOpen -> True
  OutcomeCircuitShouldStayClosed -> False
