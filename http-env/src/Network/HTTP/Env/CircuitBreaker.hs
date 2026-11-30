{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A circuit breaker guarding one dependency.
module Network.HTTP.Env.CircuitBreaker
  ( -- * Settings
    CircuitBreakerSettings (..),
    defaultCircuitBreakerSettings,
    CircuitBreakerLimits (..),
    circuitBreakerLimits,

    -- * State machine (pure)
    CircuitState (..),
    Outcome (..),
    Admission (..),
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
import Network.HTTP.Env.Numeric (nanosToNominalDiffTime, nominalDiffTimeToNanos)
import UnliftIO

-- | When a breaker opens and when it probes again.
data CircuitBreakerSettings = CircuitBreakerSettings
  { -- | Consecutive failed requests that open the breaker; at least 1.
    circuitBreakerSettingsFailureThreshold :: !Word,
    -- | How long the breaker stays open before a probe.
    -- Positive: a zero cooldown would admit every concurrent caller as a probe.
    circuitBreakerSettingsResetTimeout :: !NominalDiffTime
  }
  deriving (Show, Eq, Generic)

instance Validity CircuitBreakerSettings where
  validate = validateCircuitBreakerSettings

-- Equivalent: genericValidate of a count and a duration is always valid.
-- Matched positionally so that a new field fails to compile here.
validateCircuitBreakerSettings :: CircuitBreakerSettings -> Validation
validateCircuitBreakerSettings settings@(CircuitBreakerSettings threshold resetTimeout) =
  mconcat
    [ genericValidate settings,
      declare "the failure threshold is at least 1" $ threshold >= 1,
      declare "the reset timeout is positive" $ resetTimeout > 0
    ]
{-# ANN validateCircuitBreakerSettings ("DisableMutation: ListLit" :: String) #-}

-- | Settings for a typical flaky network dependency.
defaultCircuitBreakerSettings :: CircuitBreakerSettings
defaultCircuitBreakerSettings =
  CircuitBreakerSettings
    { circuitBreakerSettingsFailureThreshold = 5,
      circuitBreakerSettingsResetTimeout = 30
    }

-- | The state of the circuit, with monotonic-clock times in nanoseconds.
data CircuitState
  = -- | Calls pass through; carries the consecutive failure count.
    CircuitStateClosed !Word
  | -- | Calls fail fast; carries when the circuit opened.
    CircuitStateOpen !Word64
  | -- | A probe is in flight since the carried time.
    -- A probe older than the reset timeout is stale and replaced, so a probe
    -- that threw cannot wedge the breaker.
    CircuitStateHalfOpen !Word64
  deriving (Show, Eq, Generic)

instance Validity CircuitState

-- | How the caller classifies the result of an admitted call.
data Outcome
  = OutcomeCircuitShouldStayClosed
  | OutcomeCircuitShouldOpen
  deriving (Show, Generic)

instance Validity Outcome

-- | What a call was admitted as, so that only the probe decides a half-open
-- circuit.
data Admission
  = -- | While closed.
    AdmissionClosed
  | -- | As the probe started at the carried time.
    AdmissionProbe !Word64
  deriving (Show, Eq, Generic)

instance Validity Admission

-- | Whether to run a call.
data Decision
  = DecisionAllow !Admission
  | DecisionReject
  deriving (Show, Eq, Generic)

instance Validity Decision

-- | What a breaker is doing, for a person or a dashboard.
data CircuitReport
  = CircuitReportClosed
  | -- | A probe is in flight, or the next caller will be one.
    CircuitReportProbing
  | -- | No probe is due yet.
    CircuitReportRejecting
  deriving (Show, Eq, Generic)

instance Validity CircuitReport

-- | Either the breaker was open, or the call failed with its own error.
data CircuitBreakerError e
  = -- | The breaker is open, so nothing was sent.
    CircuitBreakerErrorOpen
  | -- | The call was made and failed with the dependency's own error.
    CircuitBreakerErrorUnderlying !e
  deriving (Show, Eq, Generic)

instance (Validity e) => Validity (CircuitBreakerError e)

-- | Whether to admit a call, and the state to store before running it.
decide :: CircuitBreakerLimits -> Word64 -> CircuitState -> (Decision, CircuitState)
decide limits now = \case
  CircuitStateClosed n -> (DecisionAllow AdmissionClosed, CircuitStateClosed n)
  CircuitStateHalfOpen startedAt
    | expired startedAt -> (DecisionAllow (AdmissionProbe now), CircuitStateHalfOpen now)
    | otherwise -> (DecisionReject, CircuitStateHalfOpen startedAt)
  CircuitStateOpen openedAt
    | expired openedAt -> (DecisionAllow (AdmissionProbe now), CircuitStateHalfOpen now)
    | otherwise -> (DecisionReject, CircuitStateOpen openedAt)
  where
    -- Compared as integers, because a concurrent caller can stamp 't' after
    -- this one read 'now', so an unsigned difference would wrap, and adding
    -- the timeout to 't' instead could overflow.
    expired t = toInteger now - toInteger t >= toInteger resetNanos
    resetNanos = circuitBreakerLimitsResetTimeoutNanos limits

-- | Fold the outcome of an admitted call into the state.
recordOutcome :: CircuitBreakerLimits -> Word64 -> Admission -> Outcome -> CircuitState -> CircuitState
recordOutcome limits now admission outcome = \case
  CircuitStateClosed n -> case outcome of
    OutcomeCircuitShouldStayClosed -> CircuitStateClosed 0
    OutcomeCircuitShouldOpen ->
      let n' = n + 1
       in if n' >= circuitBreakerLimitsFailureThreshold limits
            then CircuitStateOpen now
            else CircuitStateClosed n'
  CircuitStateHalfOpen startedAt -> case admission of
    AdmissionProbe probeStartedAt
      | probeStartedAt == startedAt -> case outcome of
          OutcomeCircuitShouldStayClosed -> CircuitStateClosed 0
          OutcomeCircuitShouldOpen -> CircuitStateOpen now
    -- A call admitted before the probe, or a stale probe, says nothing about it.
    AdmissionProbe _ -> CircuitStateHalfOpen startedAt
    AdmissionClosed -> CircuitStateHalfOpen startedAt
  -- Only calls admitted before it opened, or a stale probe, finish while open.
  CircuitStateOpen openedAt -> CircuitStateOpen openedAt

-- | What to report about a circuit in this state at this time.
circuitReport :: CircuitBreakerLimits -> Word64 -> CircuitState -> CircuitReport
circuitReport limits now = \case
  CircuitStateClosed _ -> CircuitReportClosed
  CircuitStateHalfOpen _ -> CircuitReportProbing
  CircuitStateOpen openedAt ->
    case decide limits now (CircuitStateOpen openedAt) of
      (DecisionAllow _, _) -> CircuitReportProbing
      (DecisionReject, _) -> CircuitReportRejecting

-- | A breaker's settings in the units its state machine compares.
data CircuitBreakerLimits = CircuitBreakerLimits
  { circuitBreakerLimitsFailureThreshold :: !Word,
    circuitBreakerLimitsResetTimeoutNanos :: !Word64
  }

-- | Resolve a breaker's settings.
circuitBreakerLimits :: CircuitBreakerSettings -> CircuitBreakerLimits
circuitBreakerLimits settings =
  -- Floored at 1 ns: a sub-nanosecond timeout would round to 0 and re-admit a
  -- just-stamped half-open, breaking the single-probe guarantee.
  let resetTimeoutNanos = max 1 (nominalDiffTimeToNanos (circuitBreakerSettingsResetTimeout settings))
   in CircuitBreakerLimits
        { circuitBreakerLimitsFailureThreshold = circuitBreakerSettingsFailureThreshold settings,
          circuitBreakerLimitsResetTimeoutNanos = resetTimeoutNanos
        }

-- | A live circuit breaker.
data CircuitBreakerEnv = CircuitBreakerEnv
  { circuitBreakerEnvName :: !Text,
    circuitBreakerEnvLimits :: !CircuitBreakerLimits,
    circuitBreakerEnvState :: !(TVar CircuitState),
    circuitBreakerEnvLog :: !(Loc -> LogSource -> LogLevel -> LogStr -> IO ())
  }

-- | A closed breaker, named for the dependency it guards.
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

-- | The name this breaker was created with.
circuitBreakerName :: CircuitBreakerEnv -> Text
circuitBreakerName = circuitBreakerEnvName

-- | How long this breaker stays open before a probe.
circuitBreakerResetTimeout :: CircuitBreakerEnv -> NominalDiffTime
circuitBreakerResetTimeout = nanosToNominalDiffTime . circuitBreakerLimitsResetTimeoutNanos . circuitBreakerEnvLimits

-- | The stored state, without advancing it.
readCircuitBreakerState :: (MonadIO m) => CircuitBreakerEnv -> m CircuitState
readCircuitBreakerState = readTVarIO . circuitBreakerEnvState

-- | What this breaker is doing right now.
-- Stores nothing, so asking cannot spend the half-open probe.
peekCircuitBreaker :: (MonadIO m) => CircuitBreakerEnv -> m CircuitReport
peekCircuitBreaker env = do
  now <- liftIO getMonotonicTimeNSec
  circuitState <- readTVarIO (circuitBreakerEnvState env)
  pure (circuitReport (circuitBreakerEnvLimits env) now circuitState)

-- | Atomically apply 'decide' and store its state.
admit :: (MonadIO m) => CircuitBreakerEnv -> m Decision
admit env = do
  now <- liftIO getMonotonicTimeNSec
  atomically $ do
    st <- readTVar (circuitBreakerEnvState env)
    let (d, !st') = decide (circuitBreakerEnvLimits env) now st
    writeTVar (circuitBreakerEnvState env) st'
    pure d

-- | Atomically fold an outcome into the state, logging opening and closing.
-- A failed probe re-opening is not logged: it is the same outage.
recordCurrent :: (MonadIO m) => CircuitBreakerEnv -> Admission -> Outcome -> m ()
recordCurrent env admission outcome = do
  now <- liftIO getMonotonicTimeNSec
  (old, new) <- atomically $ do
    old <- readTVar (circuitBreakerEnvState env)
    let !new = recordOutcome (circuitBreakerEnvLimits env) now admission outcome old
    writeTVar (circuitBreakerEnvState env) new
    pure (old, new)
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

-- | Run an action behind the breaker, unless it is open.
-- Exceptions propagate uncounted.
guardCircuitBreaker ::
  (MonadIO m) =>
  CircuitBreakerEnv ->
  (Either e a -> Outcome) ->
  m (Either e a) ->
  m (Either (CircuitBreakerError e) a)
guardCircuitBreaker env classify action =
  admit env >>= \case
    DecisionReject -> pure (Left CircuitBreakerErrorOpen)
    DecisionAllow admission -> do
      res <- action
      recordCurrent env admission (classify res)
      pure (left CircuitBreakerErrorUnderlying res)
