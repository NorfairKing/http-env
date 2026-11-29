{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Network.HTTP.Env.CircuitBreakerSpec (spec) where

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
import Network.HTTP.Env.CircuitBreaker
import Network.HTTP.Env.CircuitBreaker.Gen ()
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
  let t0 :: Word64
      t0 = 1_000_000_000

  let seconds :: Word64 -> Word64
      seconds n = n * 1_000_000_000

  describe "GenValid" $ do
    genValidSpec @CircuitBreakerSettings
    genValidSpec @CircuitState
    genValidSpec @Outcome
    genValidSpec @Admission
    genValidSpec @Decision
    genValidSpec @CircuitReport
    genValidSpec @(CircuitBreakerError Bool)

  let settings =
        CircuitBreakerSettings
          { circuitBreakerSettingsFailureThreshold = 3,
            circuitBreakerSettingsResetTimeout = 30
          }

  describe "decide" $ do
    it "rejects while open before a reset timeout too long to count in nanoseconds" $
      let limits = circuitBreakerLimits defaultCircuitBreakerSettings {circuitBreakerSettingsResetTimeout = 18446744073.709551616}
       in fst (decide limits 2_000_000_000 (CircuitStateOpen 1_000_000_000)) `shouldBe` DecisionReject
    it "admits and leaves the state unchanged when closed" $
      decide (circuitBreakerLimits settings) t0 (CircuitStateClosed 1) `shouldBe` (DecisionAllow AdmissionClosed, CircuitStateClosed 1)
    it "rejects while a fresh probe is in flight (half-open)" $
      decide (circuitBreakerLimits settings) t0 (CircuitStateHalfOpen t0) `shouldBe` (DecisionReject, CircuitStateHalfOpen t0)
    it "admits a fresh probe once a half-open has been stale for the reset timeout" $
      decide (circuitBreakerLimits settings) (t0 + seconds 30) (CircuitStateHalfOpen t0) `shouldBe` (DecisionAllow (AdmissionProbe (t0 + seconds 30)), CircuitStateHalfOpen (t0 + seconds 30))
    it "rejects while open, before the reset timeout" $
      decide (circuitBreakerLimits settings) (t0 + seconds 29) (CircuitStateOpen t0) `shouldBe` (DecisionReject, CircuitStateOpen t0)
    it "admits a probe once the reset timeout has elapsed" $
      decide (circuitBreakerLimits settings) (t0 + seconds 30) (CircuitStateOpen t0) `shouldBe` (DecisionAllow (AdmissionProbe (t0 + seconds 30)), CircuitStateHalfOpen (t0 + seconds 30))
    it "rejects while open when the stamp is later than the time it is given" $
      decide (circuitBreakerLimits settings) t0 (CircuitStateOpen (t0 + seconds 1)) `shouldBe` (DecisionReject, CircuitStateOpen (t0 + seconds 1))
    it "rejects at the moment it opened, however short the reset timeout" $
      decide
        (circuitBreakerLimits (settings {circuitBreakerSettingsResetTimeout = 0.000000000001}))
        t0
        (CircuitStateOpen t0)
        `shouldBe` (DecisionReject, CircuitStateOpen t0)

  describe "recordOutcome" $ do
    it "ignores a call admitted before the probe while half-open" $
      map
        (\outcome -> recordOutcome (circuitBreakerLimits settings) (t0 + seconds 1) AdmissionClosed outcome (CircuitStateHalfOpen t0))
        [OutcomeCircuitShouldStayClosed, OutcomeCircuitShouldOpen]
        `shouldBe` [CircuitStateHalfOpen t0, CircuitStateHalfOpen t0]
    it "ignores a stale probe while half-open" $
      map
        (\outcome -> recordOutcome (circuitBreakerLimits settings) (t0 + seconds 1) (AdmissionProbe (t0 - 1)) outcome (CircuitStateHalfOpen t0))
        [OutcomeCircuitShouldStayClosed, OutcomeCircuitShouldOpen]
        `shouldBe` [CircuitStateHalfOpen t0, CircuitStateHalfOpen t0]
    it "lets a probe's success close the breaker after an older call failed late" $
      let limits = circuitBreakerLimits defaultCircuitBreakerSettings
       in recordOutcome limits 3 (AdmissionProbe 1) OutcomeCircuitShouldStayClosed (recordOutcome limits 2 AdmissionClosed OutcomeCircuitShouldOpen (CircuitStateHalfOpen 1))
            `shouldBe` CircuitStateClosed 0
    it "clears the failure count on success" $
      recordOutcome (circuitBreakerLimits settings) t0 AdmissionClosed OutcomeCircuitShouldStayClosed (CircuitStateClosed 2) `shouldBe` CircuitStateClosed 0
    it "increments the failure count below the threshold" $
      recordOutcome (circuitBreakerLimits settings) t0 AdmissionClosed OutcomeCircuitShouldOpen (CircuitStateClosed 1) `shouldBe` CircuitStateClosed 2
    it "opens once the failure count reaches the threshold" $
      recordOutcome (circuitBreakerLimits settings) t0 AdmissionClosed OutcomeCircuitShouldOpen (CircuitStateClosed 2) `shouldBe` CircuitStateOpen t0
    it "closes when the half-open probe succeeds" $
      recordOutcome (circuitBreakerLimits settings) t0 (AdmissionProbe t0) OutcomeCircuitShouldStayClosed (CircuitStateHalfOpen t0) `shouldBe` CircuitStateClosed 0
    it "re-opens when the half-open probe fails" $
      recordOutcome (circuitBreakerLimits settings) t0 (AdmissionProbe t0) OutcomeCircuitShouldOpen (CircuitStateHalfOpen t0) `shouldBe` CircuitStateOpen t0
    it "leaves an already-open circuit open on a late success" $
      recordOutcome (circuitBreakerLimits settings) (t0 + seconds 5) AdmissionClosed OutcomeCircuitShouldStayClosed (CircuitStateOpen t0) `shouldBe` CircuitStateOpen t0
    it "leaves an already-open circuit open on a late failure" $
      recordOutcome (circuitBreakerLimits settings) (t0 + seconds 5) AdmissionClosed OutcomeCircuitShouldOpen (CircuitStateOpen t0) `shouldBe` CircuitStateOpen t0

  describe "circuitReport" $ do
    it "is closed when a closed circuit has nothing against it" $
      circuitReport (circuitBreakerLimits settings) t0 (CircuitStateClosed 0) `shouldBe` CircuitReportClosed
    it "is closed when a closed circuit has counted a failure" $
      circuitReport (circuitBreakerLimits settings) t0 (CircuitStateClosed 1) `shouldBe` CircuitReportClosed
    it "is rejecting while open, before the reset timeout" $
      circuitReport (circuitBreakerLimits settings) (t0 + seconds 29) (CircuitStateOpen t0) `shouldBe` CircuitReportRejecting
    it "is probing while a fresh probe is in flight" $
      circuitReport (circuitBreakerLimits settings) t0 (CircuitStateHalfOpen t0) `shouldBe` CircuitReportProbing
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

  let classify = \case
        Left () -> OutcomeCircuitShouldOpen
        Right () -> OutcomeCircuitShouldStayClosed
  let failing = pure (Left () :: Either () ())
  let succeeding = pure (Right () :: Either () ())
  let shortReset = 0.05
  let pastShortReset = threadDelay 250_000

  describe "peekCircuitBreaker" $ do
    -- A long cooldown, so a loaded machine cannot cross it mid-test.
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

      replicateM_ 5 (peekCircuitBreaker breaker `shouldReturn` CircuitReportProbing)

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
      guardCircuitBreaker breaker classify failing `shouldReturn` Left CircuitBreakerErrorOpen

    it "admits at most one probe when many callers cross the half-open boundary at once" $ do
      -- A wide reset window, so a thread delayed under load cannot re-probe.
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
      threadDelay 600_000
      admittedVar <- newTVarIO (0 :: Int)
      let probe =
            guardCircuitBreaker breaker classify $ do
              atomically $ modifyTVar' admittedVar (+ 1)
              -- Held so that the other callers reach 'admit' while it is in flight.
              threadDelay 100_000
              pure (Left () :: Either () ())
      _ <- mapConcurrently (const probe) [1 .. 50 :: Int]
      admitted <- readTVarIO admittedVar
      admitted `shouldBe` 1

    it "recovers if a half-open probe throws instead of reporting (no permanent wedge)" $ do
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
      pastShortReset
      guardCircuitBreaker breaker classify succeeding `shouldReturn` Right ()

    it "logs an error naming the breaker when it opens" $ do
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
      _ <- guardCircuitBreaker breaker classify failing
      logs <- readIORef logsRef
      logs `shouldBe` [(LevelError, "Circuit breaker opened: named-breaker")]

    it "does not log an error again when a failed probe re-opens the breaker" $ do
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
      _ <- guardCircuitBreaker breaker classify failing
      logs <- readIORef logsRef
      logs `shouldBe` [(LevelError, "Circuit breaker opened: named-breaker")]

    it "does not log when the breaker stays closed" $ do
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
      logs
        `shouldBe` [ (LevelInfo, "Circuit breaker closed: named-breaker"),
                     (LevelError, "Circuit breaker opened: named-breaker")
                   ]
