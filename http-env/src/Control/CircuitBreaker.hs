{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A small, single-circuit circuit breaker.
--
-- A circuit breaker sits in front of calls to one flaky dependency. While the
-- dependency is healthy the breaker is /closed/ and calls pass through. Once
-- calls fail often enough the breaker /opens/ and further calls fail fast,
-- without even attempting the dependency, until a cooldown elapses. After the
-- cooldown the breaker goes /half-open/ and lets a single probe call through:
-- if it succeeds the breaker closes again, otherwise it re-opens.
--
-- This complements 'Control.Retry'-style retries: retries absorb a single
-- transient blip, the breaker stops a /sustained/ outage from being hammered
-- by every caller (which both wastes the callers' time and keeps the
-- struggling dependency from recovering). A retried call belongs inside a
-- breaker rather than around one, so that the threshold counts requests;
-- 'Control.CircuitBreaker.Retry' is where the two are put together.
--
-- One 'CircuitBreakerEnv' guards exactly one dependency. To guard several
-- (e.g. one per host) make several breakers.
--
-- The state machine is the two pure functions 'decide' and 'recordOutcome';
-- 'guardCircuitBreaker' is the thin shell that runs them against the
-- breaker's 'TVar', reading a monotonic clock with 'getMonotonicTimeNSec' so
-- the cooldown is robust to wall-clock adjustments (NTP steps, manual changes).
--
-- Separately from deciding whether to call, a breaker can be asked what it is
-- doing, for a dashboard or for a person: that is 'peekCircuitBreaker' and the
-- 'CircuitReport' it answers with.
-- Whether a dependency has been failing while the circuit is still closed is
-- not the breaker's question: see 'Control.FailureBudget'.
module Control.CircuitBreaker
  ( -- * Settings
    CircuitBreakerSettings (..),
    defaultCircuitBreakerSettings,
    CircuitBreakerLimits (..),
    circuitBreakerLimits,

    -- * State machine (pure)
    CircuitState (..),
    Outcome (..),
    Decision (..),
    CircuitReport (..),
    decide,
    recordOutcome,
    circuitReport,

    -- * Running actions
    CircuitBreakerEnv,
    newCircuitBreaker,
    circuitBreakerName,
    circuitBreakerResetTimeout,
    readCircuitBreakerState,
    peekCircuitBreaker,
    CircuitBreakerError (..),
    guardCircuitBreaker,
  )
where

import Control.Arrow (left)
import Control.CircuitBreaker.Numeric (nanosToNominalDiffTime, nominalDiffTimeToDouble)
import Control.Monad (when)
import Control.Monad.Logger.CallStack
  ( Loc,
    LogLevel,
    LogSource,
    LogStr,
    MonadLoggerIO,
    askLoggerIO,
    logError,
    logInfo,
    runLoggingT,
  )
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime)
import Data.Validity
import Data.Validity.Time ()
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import UnliftIO

-- | How a breaker decides to open and when it tries to recover.
data CircuitBreakerSettings = CircuitBreakerSettings
  { -- | How many consecutive failures trip the breaker open. Must be >= 1.
    --
    -- A failure is one request, so a retried call spends as many of these as it
    -- makes attempts (see 'Control.CircuitBreaker.Retry').
    circuitBreakerSettingsFailureThreshold :: !Word,
    -- | How long the breaker stays open before it admits a probe call. Must be
    -- > 0: a zero (or negative) cooldown would admit every concurrent caller as
    -- a probe at once, defeating the single-probe half-open guarantee.
    circuitBreakerSettingsResetTimeout :: !NominalDiffTime
  }
  deriving (Show, Eq, Generic)

instance Validity CircuitBreakerSettings where
  validate = validateCircuitBreakerSettings

-- A top-level binding so the 'ListLit' mutation that drops 'genericValidate'
-- can be disabled precisely: a count and a duration are always valid, so
-- dropping it leaves an equivalent validator no test can distinguish.
--
-- Matched positionally on purpose, unlike every construction of this type: a
-- record pattern would silently ignore a field added later, where this fails
-- to compile until the new field has been considered here.
validateCircuitBreakerSettings :: CircuitBreakerSettings -> Validation
validateCircuitBreakerSettings settings@(CircuitBreakerSettings threshold resetTimeout) =
  mconcat
    [ genericValidate settings,
      declare "the failure threshold is at least 1" $ threshold >= 1,
      declare "the reset timeout is positive" $ resetTimeout > 0
    ]
{-# ANN validateCircuitBreakerSettings ("DisableMutation: ListLit" :: String) #-}

-- | A reasonable default for a typical flaky network dependency: open after a
-- handful of consecutive failures, then probe again after a short cooldown.
defaultCircuitBreakerSettings :: CircuitBreakerSettings
defaultCircuitBreakerSettings =
  CircuitBreakerSettings
    { circuitBreakerSettingsFailureThreshold = 5,
      circuitBreakerSettingsResetTimeout = 30
    }

-- | The state of the circuit. The times carried by 'CircuitStateOpen' and
-- 'CircuitStateHalfOpen' are monotonic-clock readings in nanoseconds (from
-- 'getMonotonicTimeNSec'), not wall-clock times.
data CircuitState
  = -- | Healthy: calls pass through. Carries the number of consecutive
    -- failures seen so far (reset to 0 by any success).
    CircuitStateClosed !Word
  | -- | Tripped: calls fail fast until the reset timeout elapses past the
    -- carried time at which the circuit opened.
    CircuitStateOpen !Word64
  | -- | A single probe call is in flight (since the carried time); concurrent
    -- callers fail fast. A probe can still be in flight a whole reset timeout
    -- later if it threw and never reported an outcome. In that case the
    -- half-open is treated as stale and a fresh probe is admitted, so the
    -- breaker can never wedge permanently.
    CircuitStateHalfOpen !Word64
  deriving (Show, Eq, Generic)

instance Validity CircuitState

-- | The result of an admitted call, as the breaker sees it. The caller
-- classifies its own result into one of these (e.g. a connection error is a
-- 'OutcomeCircuitShouldOpen' but an HTTP 404 is a
-- 'OutcomeCircuitShouldStayClosed' as far as the breaker is concerned: the
-- dependency is up, it just said no).
data Outcome
  = OutcomeCircuitShouldStayClosed
  | OutcomeCircuitShouldOpen
  deriving (Show, Generic)

instance Validity Outcome

-- | What 'decide' tells the caller to do.
data Decision
  = -- | Run the call (the circuit is closed, or this is the half-open probe).
    DecisionAllow
  | -- | Short-circuit: the breaker is open.
    DecisionReject
  deriving (Show, Eq, Generic)

instance Validity Decision

-- | What a breaker is doing, for a reporter that tells a person or a dashboard
-- about it rather than deciding whether to call.
--
-- Three answers rather than 'Decision'\'s two, because a circuit that is
-- rejecting may be part way back, with a probe through or about to go out,
-- which is worth distinguishing from one that has given up for now.
data CircuitReport
  = -- | Calls are passing through.
    CircuitReportClosed
  | -- | The circuit has tripped and is on its way back: a probe is in flight,
    -- or the next caller will be admitted as one. Everyone else fails fast.
    CircuitReportProbing
  | -- | Calls are not being attempted at all, and not even a probe is due yet.
    CircuitReportRejecting
  deriving (Show, Eq, Generic)

instance Validity CircuitReport

-- | The error channel of a circuit-breaker-guarded call: either the breaker was
-- open so the call was not attempted ('CircuitBreakerErrorOpen'), or the call
-- ran and produced its own error @e@ ('CircuitBreakerErrorUnderlying'). Keeping
-- the two structurally distinct lets callers tell a fast-fail apart from a real
-- failure (so they can, for example, log the former at a lower level) without
-- inspecting a wrapped exception.
data CircuitBreakerError e
  = CircuitBreakerErrorOpen
  | CircuitBreakerErrorUnderlying !e
  deriving (Show, Eq, Generic)

instance (Validity e) => Validity (CircuitBreakerError e)

-- | Given the current time and state, decide whether to admit a call and what
-- state to store /before/ running it.
--
-- 'decide' admits a probe (transitioning to @'CircuitStateHalfOpen' now@) when
-- the circuit is 'CircuitStateOpen' and the reset timeout has elapsed, /or/
-- when it is already 'CircuitStateHalfOpen' but that probe has itself been
-- outstanding longer than the reset timeout (a stale probe that never reported
-- back, e.g. because it threw). The caller that crosses the boundary becomes
-- the probe and is admitted; everyone else arriving during a fresh probe is
-- rejected. The remaining transitions happen in 'recordOutcome'.
decide :: CircuitBreakerLimits -> Word64 -> CircuitState -> (Decision, CircuitState)
decide limits now = \case
  CircuitStateClosed n -> (DecisionAllow, CircuitStateClosed n)
  CircuitStateHalfOpen startedAt
    | expired startedAt -> (DecisionAllow, CircuitStateHalfOpen now)
    | otherwise -> (DecisionReject, CircuitStateHalfOpen startedAt)
  CircuitStateOpen openedAt
    | expired openedAt -> (DecisionAllow, CircuitStateHalfOpen now)
    | otherwise -> (DecisionReject, CircuitStateOpen openedAt)
  where
    -- Added rather than subtracted, because a concurrent caller can stamp 't'
    -- after this one read 'now', and an unsigned difference would wrap.
    -- The reset timeout is at least a nanosecond ('circuitBreakerLimits'), so a
    -- freshly stamped time is never expired.
    expired t = now >= t + resetNanos
    resetNanos = circuitBreakerLimitsResetTimeoutNanos limits

-- | Fold the outcome of an admitted call back into the state.
--
-- A success always closes the circuit and clears the failure count. A failure
-- in 'CircuitStateClosed' increments the count and opens the circuit once it
-- reaches the threshold; a failure of the half-open probe re-opens immediately.
recordOutcome :: CircuitBreakerLimits -> Word64 -> Outcome -> CircuitState -> CircuitState
recordOutcome limits now outcome = \case
  CircuitStateClosed n -> case outcome of
    OutcomeCircuitShouldStayClosed -> CircuitStateClosed 0
    OutcomeCircuitShouldOpen ->
      let n' = n + 1
       in if n' >= circuitBreakerLimitsFailureThreshold limits
            then CircuitStateOpen now
            else CircuitStateClosed n'
  CircuitStateHalfOpen _ -> case outcome of
    OutcomeCircuitShouldStayClosed -> CircuitStateClosed 0
    OutcomeCircuitShouldOpen -> CircuitStateOpen now
  -- A call is only ever admitted from 'CircuitStateClosed' or (as the probe)
  -- 'CircuitStateHalfOpen', so we never record an outcome against
  -- 'CircuitStateOpen'. Leave it open if we somehow do, rather than silently
  -- resetting.
  CircuitStateOpen openedAt -> CircuitStateOpen openedAt

-- | What to report about a circuit in this state at this time.
--
-- It takes 'decide'\'s arguments, and asks 'decide' itself rather than being
-- handed a 'Decision', so that it cannot be given a decision that was made
-- from some other state.
--
-- 'CircuitStateOpen' is the only state that consults 'decide', because its
-- cooldown elapsing is the one transition that happens on the clock rather
-- than on a call: until a real caller arrives to be the probe the circuit goes
-- on reading as open, and 'decide' is what knows whether it would admit one.
circuitReport :: CircuitBreakerLimits -> Word64 -> CircuitState -> CircuitReport
circuitReport limits now = \case
  CircuitStateClosed _ -> CircuitReportClosed
  -- A fresh probe in flight, or a stale one about to be replaced: either way
  -- the circuit is trying the dependency rather than having given up on it.
  CircuitStateHalfOpen _ -> CircuitReportProbing
  CircuitStateOpen openedAt ->
    case decide limits now (CircuitStateOpen openedAt) of
      (DecisionAllow, _) -> CircuitReportProbing
      (DecisionReject, _) -> CircuitReportRejecting

-- | What a breaker's settings come to, resolved once when it is made, in the
-- units its state machine compares: a count, and a monotonic-clock duration
-- in nanoseconds to compare against 'getMonotonicTimeNSec' readings.
data CircuitBreakerLimits = CircuitBreakerLimits
  { circuitBreakerLimitsFailureThreshold :: !Word,
    circuitBreakerLimitsResetTimeoutNanos :: !Word64
  }

-- | Resolve a breaker's settings.
--
-- The reset timeout is floored at 1 ns: the reset timeout is positive (a 'CircuitBreakerSettings'
-- invariant), but a sub-nanosecond value would round to 0, and a 0-ns reset
-- re-admits a just-stamped half-open immediately, breaking the single-probe
-- guarantee. Flooring at 1 ns keeps that guarantee for every valid setting.
circuitBreakerLimits :: CircuitBreakerSettings -> CircuitBreakerLimits
circuitBreakerLimits settings =
  let resetTimeoutNanos = max 1 (round (nominalDiffTimeToDouble (circuitBreakerSettingsResetTimeout settings) * 1_000_000_000))
   in CircuitBreakerLimits
        { circuitBreakerLimitsFailureThreshold = circuitBreakerSettingsFailureThreshold settings,
          circuitBreakerLimitsResetTimeoutNanos = resetTimeoutNanos
        }

-- | A live circuit breaker: what its settings come to plus the shared, mutable state of the
-- one circuit it guards. It also carries a human-readable name (which says
-- which dependency this is, both in the log and wherever the breaker is
-- reported) and the logging function captured at construction, so it can log
-- from the plain-'MonadIO' call paths without threading a 'MonadLogger'
-- constraint through them.
data CircuitBreakerEnv = CircuitBreakerEnv
  { circuitBreakerEnvName :: !Text,
    circuitBreakerEnvLimits :: !CircuitBreakerLimits,
    circuitBreakerEnvState :: !(TVar CircuitState),
    circuitBreakerEnvLog :: !(Loc -> LogSource -> LogLevel -> LogStr -> IO ())
  }

-- | Create a closed circuit breaker with the given name. The name identifies
-- the guarded dependency in the error logged when the breaker opens and
-- wherever else the breaker is reported, so make it distinct per dependency
-- (e.g. @"github"@, @"leader"@). The current logging function is captured here
-- so the breaker can log when it opens without the call paths needing a
-- 'MonadLogger' constraint.
newCircuitBreaker :: (MonadLoggerIO m) => Text -> CircuitBreakerSettings -> m CircuitBreakerEnv
newCircuitBreaker name settings = do
  logFunc <- askLoggerIO
  stateVar <- newTVarIO (CircuitStateClosed 0)
  pure
    CircuitBreakerEnv
      { circuitBreakerEnvName = name,
        circuitBreakerEnvLimits = circuitBreakerLimits settings,
        circuitBreakerEnvState = stateVar,
        circuitBreakerEnvLog = logFunc
      }

-- | The name this breaker was created with, which is how the dependency it
-- guards is identified to anything outside this module.
circuitBreakerName :: CircuitBreakerEnv -> Text
circuitBreakerName = circuitBreakerEnvName

-- | The reset timeout (cooldown) this breaker was configured with: how long it
-- stays open before admitting a probe. Exposed so a caller that fast-failed on
-- an open breaker can wait at least this long before retrying, rather than
-- retrying into the still-open breaker.
circuitBreakerResetTimeout :: CircuitBreakerEnv -> NominalDiffTime
circuitBreakerResetTimeout = nanosToNominalDiffTime . circuitBreakerLimitsResetTimeoutNanos . circuitBreakerEnvLimits

-- | Look at the circuit without touching it, to decide whether to keep calling.
--
-- Deliberately not 'admit': this neither counts as a call nor advances the
-- state machine, so an 'CircuitStateOpen' breaker whose cooldown has elapsed
-- still reads as 'CircuitStateOpen' here until a real caller arrives to become
-- the probe.
--
-- This is the circuit as a caller needs it, which is why
-- 'Control.CircuitBreaker.Retry.keepTrying' reads it. To tell a person or a
-- dashboard how a dependency is doing, use 'peekCircuitBreaker' instead.
readCircuitBreakerState :: (MonadIO m) => CircuitBreakerEnv -> m CircuitState
readCircuitBreakerState = readTVarIO . circuitBreakerEnvState

-- | What this breaker is doing right now.
--
-- More than 'readCircuitBreakerState' says: the circuit reads as open until a
-- real caller arrives to become the probe, so on a service that calls the
-- dependency rarely it would go on reading as open long after the cooldown
-- passed. 'circuitReport' answers past that.
--
-- Deliberately not 'admit': this neither counts as a call nor stores the state
-- 'decide' computes, because asking must not spend the single half-open probe
-- on nobody's call.
peekCircuitBreaker :: (MonadIO m) => CircuitBreakerEnv -> m CircuitReport
peekCircuitBreaker env = do
  now <- liftIO getMonotonicTimeNSec
  circuitState <- readTVarIO (circuitBreakerEnvState env)
  pure (circuitReport (circuitBreakerEnvLimits env) now circuitState)

-- | Atomically apply 'decide' to the current state, store the result, and
-- return the decision.
admit :: (MonadIO m) => CircuitBreakerEnv -> m Decision
admit env = do
  now <- liftIO getMonotonicTimeNSec
  atomically $ do
    st <- readTVar (circuitBreakerEnvState env)
    let (d, !st') = decide (circuitBreakerEnvLimits env) now st
    writeTVar (circuitBreakerEnvState env) st'
    pure d

-- | Atomically fold an outcome (stamped with the current time) into the state.
-- The breaker /first/ tripping (a 'CircuitStateClosed'->'CircuitStateOpen'
-- transition, the dependency going down) is logged at error level so it is
-- visible and alertable, and its recovery (a transition back to
-- 'CircuitStateClosed' -- a half-open probe succeeding) at info level, both
-- naming the breaker. A failed half-open probe re-opening the breaker
-- ('CircuitStateHalfOpen'->'CircuitStateOpen') is /not/ logged: it is the same,
-- already-alerted outage still going, so paging on every probe would flood a
-- sustained outage with duplicate alerts (which is exactly what a breaker
-- exists to avoid).
recordCurrent :: (MonadIO m) => CircuitBreakerEnv -> Outcome -> m ()
recordCurrent env outcome = do
  now <- liftIO getMonotonicTimeNSec
  (old, new) <- atomically $ do
    old <- readTVar (circuitBreakerEnvState env)
    let !new = recordOutcome (circuitBreakerEnvLimits env) now outcome old
    writeTVar (circuitBreakerEnvState env) new
    pure (old, new)
  -- A closed circuit only ever leaves closed by opening.
  when (isClosed old && not (isClosed new)) $
    logThrough (logError (message "opened:"))
  when (not (isClosed old) && isClosed new) $
    logThrough (logInfo (message "closed:"))
  where
    logThrough act = liftIO (runLoggingT act (circuitBreakerEnvLog env))
    message verb = Text.pack (unwords ["Circuit breaker", verb, Text.unpack (circuitBreakerEnvName env)])
    isClosed = \case
      CircuitStateClosed _ -> True
      CircuitStateOpen _ -> False
      CircuitStateHalfOpen _ -> False

-- | Run an action behind the circuit breaker. The action's result is @'Either'
-- e a@, that is, it has its own error channel.
--
-- If the breaker is open the action is /not/ run and
-- @'Left' 'CircuitBreakerErrorOpen'@ is returned. Otherwise the action runs,
-- its result is classified into an 'Outcome' (so the caller decides what counts
-- as a failure) and folded back into the breaker state, and any underlying
-- error is surfaced as @'Left' ('CircuitBreakerErrorUnderlying' e)@. That way
-- callers can tell a fast-fail apart from a real failure.
--
-- Exceptions are not caught, so this needs only 'MonadIO', which is what the
-- servant-client and client-library call paths have: they run in monads (e.g.
-- @StateT@-based or conduit) that are not 'MonadUnliftIO', and they already
-- return their errors in-band. A synchronous exception therefore means
-- something unforeseen, and it propagates uncounted rather than being recorded
-- as evidence about the dependency.
guardCircuitBreaker ::
  (MonadIO m) =>
  CircuitBreakerEnv ->
  (Either e a -> Outcome) ->
  m (Either e a) ->
  m (Either (CircuitBreakerError e) a)
guardCircuitBreaker env classify action =
  admit env >>= \case
    DecisionReject -> pure (Left CircuitBreakerErrorOpen)
    DecisionAllow -> do
      res <- action
      recordCurrent env (classify res)
      pure (left CircuitBreakerErrorUnderlying res)
