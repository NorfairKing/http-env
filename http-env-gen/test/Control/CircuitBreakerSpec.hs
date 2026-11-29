{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Control.CircuitBreakerSpec (spec) where

import Control.CircuitBreaker
import Control.CircuitBreaker.Gen ()
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (replicateM_)
import Control.Monad.Logger.CallStack
  ( LogLevel
      ( LevelError,
        LevelInfo
      ),
    fromLogStr,
    runLoggingT,
    runNoLoggingT,
  )
import Data.Word (Word64)
import Test.Syd
import Test.Syd.Validity
import UnliftIO
  ( atomically,
    mapConcurrently,
    modifyIORef',
    modifyTVar',
    newIORef,
    newTVarIO,
    readIORef,
    readTVarIO,
  )

spec :: Spec
spec = do
  -- A fixed base monotonic time (nanoseconds, as 'getMonotonicTimeNSec' would
  -- return) that the pure time-dependent tests build offsets from.
  let t0 :: Word64
      t0 = 1_000_000_000

  -- A whole number of seconds as a nanosecond offset, for building test times.
  let seconds :: Word64 -> Word64
      seconds n = n * 1_000_000_000

  describe "GenValid" $ do
    genValidSpec @CircuitBreakerSettings
    genValidSpec @CircuitState
    genValidSpec @Outcome
    genValidSpec @Decision
    genValidSpec @CircuitReport
    genValidSpec @(CircuitBreakerError Bool)

  let settings =
        CircuitBreakerSettings
          { circuitBreakerSettingsFailureThreshold = 3,
            circuitBreakerSettingsResetTimeout = 30
          }

  describe "decide" $ do
    it "admits and leaves the state unchanged when closed" $
      decide (circuitBreakerLimits settings) t0 (CircuitStateClosed 1) `shouldBe` (DecisionAllow, CircuitStateClosed 1)
    it "rejects while a fresh probe is in flight (half-open)" $
      decide (circuitBreakerLimits settings) t0 (CircuitStateHalfOpen t0) `shouldBe` (DecisionReject, CircuitStateHalfOpen t0)
    it "admits a fresh probe once a half-open has been stale for the reset timeout" $
      decide (circuitBreakerLimits settings) (t0 + seconds 30) (CircuitStateHalfOpen t0) `shouldBe` (DecisionAllow, CircuitStateHalfOpen (t0 + seconds 30))
    it "rejects while open, before the reset timeout" $
      decide (circuitBreakerLimits settings) (t0 + seconds 29) (CircuitStateOpen t0) `shouldBe` (DecisionReject, CircuitStateOpen t0)
    it "admits a probe once the reset timeout has elapsed" $
      decide (circuitBreakerLimits settings) (t0 + seconds 30) (CircuitStateOpen t0) `shouldBe` (DecisionAllow, CircuitStateHalfOpen (t0 + seconds 30))
    -- A caller reads the clock before it reads the state, so a probe stamped by
    -- a concurrent caller in between can be later than the time it holds.
    it "rejects while open when the stamp is later than the time it is given" $
      decide (circuitBreakerLimits settings) t0 (CircuitStateOpen (t0 + seconds 1)) `shouldBe` (DecisionReject, CircuitStateOpen (t0 + seconds 1))
    -- A reset timeout that rounds to zero nanoseconds would admit every caller
    -- as the probe the moment the circuit opened.
    it "rejects at the moment it opened, however short the reset timeout" $
      decide
        (circuitBreakerLimits (settings {circuitBreakerSettingsResetTimeout = 0.000000000001}))
        t0
        (CircuitStateOpen t0)
        `shouldBe` (DecisionReject, CircuitStateOpen t0)

  describe "recordOutcome" $ do
    it "clears the failure count on success" $
      recordOutcome (circuitBreakerLimits settings) t0 OutcomeCircuitShouldStayClosed (CircuitStateClosed 2) `shouldBe` CircuitStateClosed 0
    it "increments the failure count below the threshold" $
      recordOutcome (circuitBreakerLimits settings) t0 OutcomeCircuitShouldOpen (CircuitStateClosed 1) `shouldBe` CircuitStateClosed 2
    it "opens once the failure count reaches the threshold" $
      recordOutcome (circuitBreakerLimits settings) t0 OutcomeCircuitShouldOpen (CircuitStateClosed 2) `shouldBe` CircuitStateOpen t0
    it "closes when the half-open probe succeeds" $
      recordOutcome (circuitBreakerLimits settings) t0 OutcomeCircuitShouldStayClosed (CircuitStateHalfOpen t0) `shouldBe` CircuitStateClosed 0
    it "re-opens when the half-open probe fails" $
      recordOutcome (circuitBreakerLimits settings) t0 OutcomeCircuitShouldOpen (CircuitStateHalfOpen t0) `shouldBe` CircuitStateOpen t0
    it "leaves an already-open circuit open on a late success" $
      recordOutcome (circuitBreakerLimits settings) (t0 + seconds 5) OutcomeCircuitShouldStayClosed (CircuitStateOpen t0) `shouldBe` CircuitStateOpen t0
    it "leaves an already-open circuit open on a late failure" $
      recordOutcome (circuitBreakerLimits settings) (t0 + seconds 5) OutcomeCircuitShouldOpen (CircuitStateOpen t0) `shouldBe` CircuitStateOpen t0

  describe "circuitReport" $ do
    it "is closed when a closed circuit has nothing against it" $
      circuitReport (circuitBreakerLimits settings) t0 (CircuitStateClosed 0) `shouldBe` CircuitReportClosed
    -- Failures short of the threshold are the failure budget's to report.
    it "is closed when a closed circuit has counted a failure" $
      circuitReport (circuitBreakerLimits settings) t0 (CircuitStateClosed 1) `shouldBe` CircuitReportClosed
    -- Open before its cooldown is the one state where nothing is being tried:
    -- no probe is in flight and none is due yet.
    it "is rejecting while open, before the reset timeout" $
      circuitReport (circuitBreakerLimits settings) (t0 + seconds 29) (CircuitStateOpen t0) `shouldBe` CircuitReportRejecting
    it "is probing while a fresh probe is in flight" $
      circuitReport (circuitBreakerLimits settings) t0 (CircuitStateHalfOpen t0) `shouldBe` CircuitReportProbing
    -- A probe about to go out is not the same as the dependency having
    -- answered: only a success closes the circuit back to no failures.
    it "is probing once an open circuit would admit a probe" $
      circuitReport (circuitBreakerLimits settings) (t0 + seconds 30) (CircuitStateOpen t0) `shouldBe` CircuitReportProbing
    it "is probing once a stale half-open would admit a fresh probe" $
      circuitReport (circuitBreakerLimits settings) (t0 + seconds 30) (CircuitStateHalfOpen t0) `shouldBe` CircuitReportProbing

  describe "defaultCircuitBreakerSettings" $ do
    it "has valid default settings" $
      shouldBeValid defaultCircuitBreakerSettings
    it "opens after five failures, probes after thirty seconds" $
      defaultCircuitBreakerSettings
        `shouldBe` CircuitBreakerSettings
          { circuitBreakerSettingsFailureThreshold = 5,
            circuitBreakerSettingsResetTimeout = 30
          }

  describe "Validity CircuitBreakerSettings" $ do
    it "accepts the smallest settings that make sense" $
      shouldBeValid
        CircuitBreakerSettings
          { circuitBreakerSettingsFailureThreshold = 1,
            circuitBreakerSettingsResetTimeout = 0.000000000001
          }
    it "refuses a failure threshold of zero" $
      shouldBeInvalid settings {circuitBreakerSettingsFailureThreshold = 0}
    it "refuses a reset timeout of zero" $
      shouldBeInvalid settings {circuitBreakerSettingsResetTimeout = 0}

  describe "circuitBreakerName" $
    it "gives back the name the breaker was created with" $
      forAllValid $ \name -> do
        breaker <- runNoLoggingT (newCircuitBreaker name defaultCircuitBreakerSettings)
        circuitBreakerName breaker `shouldBe` name

  -- The integration tests below use the real monotonic clock (no injected clock,
  -- no mocking) and assert through the observable behaviour of
  -- 'guardCircuitBreaker' rather than reading internal state. They steer the
  -- time-dependent behaviour by choosing the reset timeout: a long timeout keeps
  -- the breaker open for the duration of a test, a short timeout plus a
  -- 'threadDelay' longer than it makes a probe admissible. 'threadDelay'
  -- guarantees /at least/ the requested delay, so the "the reset has elapsed"
  -- direction is not flaky under load. The actions are real deterministic IO
  -- actions, not doubles. (The exact state transitions are covered above by the
  -- pure 'decide' and 'recordOutcome' tests.)
  let classify = \case
        Left () -> OutcomeCircuitShouldOpen
        Right () -> OutcomeCircuitShouldStayClosed
  let failing = pure (Left () :: Either () ())
  let succeeding = pure (Right () :: Either () ())
  -- A reset timeout short enough that a 'threadDelay' comfortably exceeds it.
  let shortReset = 0.05
  let pastShortReset = threadDelay 250_000

  describe "peekCircuitBreaker" $ do
    -- A long cooldown, because these three readings are the ones that must not
    -- move while the test is running: with a short one, a loaded machine could
    -- cross the cooldown between tripping the breaker and asking, and the last
    -- assertion would see a circuit about to probe instead of one rejecting.
    it "follows the breaker from closed down to rejecting" $ do
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 2,
                    circuitBreakerSettingsResetTimeout = 3_600
                  }
              )
          )
      peekCircuitBreaker breaker `shouldReturn` CircuitReportClosed

      _ <- guardCircuitBreaker breaker classify failing
      peekCircuitBreaker breaker `shouldReturn` CircuitReportClosed

      _ <- guardCircuitBreaker breaker classify failing
      peekCircuitBreaker breaker `shouldReturn` CircuitReportRejecting

    -- And the way back up, which needs the cooldown to elapse and so needs a
    -- short one. Only the "has elapsed" direction is asserted here, which
    -- 'threadDelay' guarantees.
    it "follows the breaker from rejecting back up to closed" $ do
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = shortReset
                  }
              )
          )
      _ <- guardCircuitBreaker breaker classify failing

      pastShortReset
      peekCircuitBreaker breaker `shouldReturn` CircuitReportProbing

      guardCircuitBreaker breaker classify succeeding `shouldReturn` Right ()
      peekCircuitBreaker breaker `shouldReturn` CircuitReportClosed

    it "leaves the probe for a real caller to spend" $ do
      -- Asking must not be what admits the probe: that would spend the single
      -- probe on nobody's call, and make the circuit depend on how often
      -- someone renders a page or Prometheus scrapes.
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = shortReset
                  }
              )
          )
      _ <- guardCircuitBreaker breaker classify failing
      pastShortReset

      -- However often it is asked, the circuit is still waiting for a probe
      -- rather than having stamped one of these as having gone out.
      replicateM_ 5 (peekCircuitBreaker breaker `shouldReturn` CircuitReportProbing)

      -- And the probe is still there for a real caller to be. Were a peek
      -- storing what it computed, this caller would arrive at a fresh
      -- half-open and be rejected instead.
      guardCircuitBreaker breaker classify succeeding `shouldReturn` Right ()
      peekCircuitBreaker breaker `shouldReturn` CircuitReportClosed

  describe "guardCircuitBreaker" $ do
    it "admits a probe once the reset timeout has elapsed, and closes on success" $ do
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 3,
                    circuitBreakerSettingsResetTimeout = shortReset
                  }
              )
          )

      replicateM_ 3 (guardCircuitBreaker breaker classify failing)

      -- After the reset timeout the next call is admitted as the probe; on
      -- success the breaker closes, so a following call is admitted too (it
      -- runs and returns the action's result rather than failing fast).
      pastShortReset
      guardCircuitBreaker breaker classify succeeding `shouldReturn` Right ()
      guardCircuitBreaker breaker classify failing `shouldReturn` Left (CircuitBreakerErrorUnderlying ())

    it "opens on in-band failures and then rejects" $ do
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 2,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
      r1 <- guardCircuitBreaker breaker classify failing
      r2 <- guardCircuitBreaker breaker classify failing
      r1 `shouldBe` Left (CircuitBreakerErrorUnderlying ())
      r2 `shouldBe` Left (CircuitBreakerErrorUnderlying ())
      -- threshold (2) reached: now it rejects without running the action.
      guardCircuitBreaker breaker classify failing `shouldReturn` Left CircuitBreakerErrorOpen

    it "admits at most one probe when many callers cross the half-open boundary at once" $ do
      -- Threshold 1 opens on the first failure; after the reset timeout the
      -- breaker is admissible again. Fire many callers concurrently and assert
      -- exactly one is admitted as the probe (the rest fast-fail). This is the
      -- single-probe guarantee that only holds for a /positive/ reset timeout.
      --
      -- Use a wide reset window (0.5s) deliberately: the "only one probe"
      -- property holds only for callers that cross the boundary within one
      -- reset window, because a stale half-open is re-admitted after the reset.
      -- A narrow window would make this test itself flaky under heavy load
      -- (e.g. while running as a mutation-testing control), where the scheduler
      -- can delay a thread long enough to re-probe. 0.5s comfortably exceeds any
      -- realistic scheduling delay for 50 cheap threads.
      let wideReset = 0.5
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = wideReset
                  }
              )
          )
      _ <- guardCircuitBreaker breaker classify failing
      threadDelay 600_000 -- exceed the 0.5s reset so the breaker is admissible
      admittedVar <- newTVarIO (0 :: Int)
      let probe =
            guardCircuitBreaker breaker classify $ do
              atomically $ modifyTVar' admittedVar (+ 1)
              -- Hold the probe briefly so the concurrent callers all reach
              -- 'admit' while it is still in flight. The probe then fails,
              -- re-opening the breaker, so even a caller the scheduler delays
              -- (up to the wide reset) fast-fails rather than re-probing.
              threadDelay 100_000
              pure (Left () :: Either () ())
      _ <- mapConcurrently (const probe) [1 .. 50 :: Int]
      admitted <- readTVarIO admittedVar
      admitted `shouldBe` 1

    it "recovers if a half-open probe throws instead of reporting (no permanent wedge)" $ do
      -- Threshold 1 opens on the first failure. guardCircuitBreaker does not
      -- catch exceptions, so a probe that throws never reports an outcome. The
      -- breaker must not be left rejecting forever: a stale half-open is
      -- re-admitted once it has itself been outstanding past the reset timeout.
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = shortReset
                  }
              )
          )
      _ <- guardCircuitBreaker breaker classify failing
      pastShortReset
      let throwing = throwIO (userError "boom") :: IO (Either () ())
      _ <-
        ( try (guardCircuitBreaker breaker classify throwing) ::
            IO (Either IOException (Either (CircuitBreakerError ()) ()))
        )
      -- The half-open probe threw without reporting; once it is stale a later
      -- call is re-admitted and succeeds, closing the breaker rather than being
      -- rejected.
      pastShortReset
      guardCircuitBreaker breaker classify succeeding `shouldReturn` Right ()

    it "logs an error naming the breaker when it opens" $ do
      -- Capture the logs the breaker emits via the logging function it captured
      -- at construction. Opening the breaker (threshold 1, one failure) must emit
      -- an error-level message that names the breaker.
      logsRef <- newIORef []
      let captureLogger _loc _source level msg =
            modifyIORef' logsRef ((level, fromLogStr msg) :)
      breaker <-
        runLoggingT
          ( newCircuitBreaker
              "named-breaker"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
          captureLogger
      -- The first failure trips the breaker.
      _ <- guardCircuitBreaker breaker classify failing
      logs <- readIORef logsRef
      logs `shouldBe` [(LevelError, "Circuit breaker opened: named-breaker")]

    it "does not log an error again when a failed probe re-opens the breaker" $ do
      -- A sustained outage keeps failing the half-open probe, which re-opens
      -- the breaker over and over. Only the first Closed->Open trip is news; a
      -- CircuitStateHalfOpen->CircuitStateOpen re-open is the same,
      -- already-alerted outage, so it must not log at error again or one outage
      -- floods the alerting with pages.
      logsRef <- newIORef []
      let captureLogger _loc _source level msg =
            modifyIORef' logsRef ((level, fromLogStr msg) :)
      breaker <-
        runLoggingT
          ( newCircuitBreaker
              "named-breaker"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = shortReset
                  }
              )
          )
          captureLogger
      -- The first failure trips Closed -> Open: the one error we expect.
      _ <- guardCircuitBreaker breaker classify failing
      -- After the reset the next failure is admitted as the half-open probe and
      -- re-opens the breaker (CircuitStateHalfOpen -> CircuitStateOpen), which
      -- must stay silent.
      pastShortReset
      _ <- guardCircuitBreaker breaker classify failing
      logs <- readIORef logsRef
      logs `shouldBe` [(LevelError, "Circuit breaker opened: named-breaker")]

    it "does not log when the breaker stays closed" $ do
      -- A success (or a single failure below the threshold) leaves the breaker
      -- closed, so nothing should be logged.
      logsRef <- newIORef []
      let captureLogger _loc _source level msg =
            modifyIORef' logsRef ((level, fromLogStr msg) :)
      breaker <-
        runLoggingT
          ( newCircuitBreaker
              "named-breaker"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 3,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
          captureLogger
      _ <- guardCircuitBreaker breaker classify failing
      _ <- guardCircuitBreaker breaker classify succeeding
      logs <- readIORef logsRef
      logs `shouldBe` []

    it "logs info naming the breaker when it closes again" $ do
      -- Threshold 1 with a short reset: one failure opens the breaker, then
      -- after the reset a probe is admitted; when it succeeds the breaker closes
      -- again, which must emit an info-level message that names the breaker.
      logsRef <- newIORef []
      let captureLogger _loc _source level msg =
            modifyIORef' logsRef ((level, fromLogStr msg) :)
      breaker <-
        runLoggingT
          ( newCircuitBreaker
              "named-breaker"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = shortReset
                  }
              )
          )
          captureLogger
      _ <- guardCircuitBreaker breaker classify failing
      pastShortReset
      _ <- guardCircuitBreaker breaker classify succeeding
      logs <- readIORef logsRef
      -- Newest first.
      logs
        `shouldBe` [ (LevelInfo, "Circuit breaker closed: named-breaker"),
                     (LevelError, "Circuit breaker opened: named-breaker")
                   ]
