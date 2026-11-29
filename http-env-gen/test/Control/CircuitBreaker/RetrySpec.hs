{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Control.CircuitBreaker.RetrySpec (spec) where

import Control.CircuitBreaker
import Control.CircuitBreaker.Gen ()
import Control.CircuitBreaker.Numeric (wordToInt)
import Control.CircuitBreaker.Retry
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.FailureBudget
import Control.Monad.Logger.CallStack (LogLevel (LevelWarn), NoLoggingT, WriterLoggingT, fromLogStr, runNoLoggingT, runWriterLoggingT)
import Control.Retry (RetryStatus, constantDelay, limitRetries, simulatePolicy)
import Data.IORef
import System.Timeout (timeout)
import Test.QuickCheck (choose, forAll)
import Test.Syd
import Test.Syd.Validity (genValidSpec, shouldBeInvalid, shouldBeValid)

-- The actions below are real deterministic IO actions that count how often they
-- ran, not doubles of a dependency: what is under test is how many attempts the
-- loop makes, which is exactly what they report.
spec :: Spec
spec = do
  let describeFault :: Either () () -> Maybe String
      describeFault = \case
        Left () -> Just "failed"
        Right () -> Nothing

  let countingFailure :: IORef Int -> RetryStatus -> NoLoggingT IO (Either () ())
      countingFailure attempts _ = liftIO $ do
        modifyIORef' attempts (+ 1)
        pure (Left ())

  -- A reset timeout short enough that a 'threadDelay' comfortably exceeds it.
  let shortReset = 0.05
  let pastShortReset = threadDelay 250_000

  describe "takingTraffic" $ do
    it "admits another attempt while the breaker is closed" $
      takingTraffic (CircuitStateClosed 2) `shouldBe` True
    it "admits none while it is open" $
      takingTraffic (CircuitStateOpen 1) `shouldBe` False
    -- A probe is one caller's, and a second attempt alongside it would be
    -- rejected. Asserted here rather than through the retry loop because a
    -- call cannot see this state as its own attempt's outcome.
    it "admits none while another caller's probe is in flight" $
      takingTraffic (CircuitStateHalfOpen 1) `shouldBe` False

  describe "retryingWithCircuitBreaker" $ do
    it "counts each attempt, so a retry budget larger than the threshold cannot outrun it" $ do
      attempts <- newIORef (0 :: Int)
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 3,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
      r <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            (Just breaker)
            Nothing
            (limitRetries 10)
            describeFault
            (countingFailure attempts)
      -- The call was attempted, so it reports what the dependency did rather
      -- than the breaker's own fast-fail.
      r `shouldBe` Left (CircuitBreakerErrorUnderlying ())
      readIORef attempts `shouldReturn` 3

      -- The breaker is open now, so a later call is not attempted at all.
      rejected <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            (Just breaker)
            Nothing
            (limitRetries 10)
            describeFault
            (countingFailure attempts)
      rejected `shouldBe` Left CircuitBreakerErrorOpen
      readIORef attempts `shouldReturn` 3

    it "answers a rejected call promptly rather than sleeping through its retry budget" $ do
      -- A rejection must end the loop, not go round it: the policy's delays are
      -- waited out between attempts, so retrying into a breaker that rejects
      -- every attempt would hold the caller for its whole budget of backoff to
      -- arrive at the answer it already had.
      attempts <- newIORef (0 :: Int)
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
      _ <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            (Just breaker)
            Nothing
            (limitRetries 0)
            describeFault
            (countingFailure attempts)
      readIORef attempts `shouldReturn` 1

      -- Thirty retries at a second each is half a minute of sleeping if the
      -- rejection is retried, where the correct answer needs no sleep at all.
      -- The budget between them is wide on purpose: a loaded machine (a
      -- mutation run, say) can hold this thread up for a while without that
      -- meaning anything, and five seconds is far more slack than the
      -- scheduler needs while staying far short of thirty.
      rejected <-
        timeout 5_000_000 $
          runNoLoggingT $
            retryingWithCircuitBreaker
              (Just breaker)
              Nothing
              (constantDelay 1_000_000 <> limitRetries 30)
              describeFault
              (countingFailure attempts)
      rejected `shouldBe` Just (Left CircuitBreakerErrorOpen)
      readIORef attempts `shouldReturn` 1

    it "spends the whole retry budget when there is no breaker" $ do
      attempts <- newIORef (0 :: Int)
      r <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            Nothing
            Nothing
            (limitRetries 3)
            describeFault
            (countingFailure attempts)
      r `shouldBe` Left (CircuitBreakerErrorUnderlying ())
      -- limitRetries 3 is the initial attempt plus three retries.
      readIORef attempts `shouldReturn` 4

    -- The budget only reports, so it hears about every faulty attempt whether
    -- or not a breaker is in the loop, including ones a retry made up for.
    it "records every faulty attempt in the failure budget, with no breaker" $ do
      attempts <- newIORef (0 :: Int)
      budget <-
        newFailureBudget
          FailureBudgetSettings
            { failureBudgetSettingsFailures = 3,
              failureBudgetSettingsWindow = 3_600
            }
      _ <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            Nothing
            (Just budget)
            (limitRetries 2)
            describeFault
            (countingFailure attempts)
      peekFailureBudget budget
        `shouldReturn` FailureBudgetReport
          { failureBudgetReportFailures = 3,
            failureBudgetReportStatus = FailureBudgetStatusExhausted
          }

    it "records nothing in the failure budget for a result that is not faulty" $ do
      budget <- newFailureBudget defaultFailureBudgetSettings
      _ <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            Nothing
            (Just budget)
            (limitRetries 2)
            describeFault
            (\_ -> pure (Right () :: Either () ()))
      peekFailureBudget budget
        `shouldReturn` FailureBudgetReport
          { failureBudgetReportFailures = 0,
            failureBudgetReportStatus = FailureBudgetStatusWithin
          }

    it "stops on a result that is not faulty even with no breaker and budget to spare" $ do
      -- Without a breaker there is nothing but the classifier to end the loop,
      -- so a result it calls healthy has to, or a success would be retried
      -- until the budget ran out.
      attempts <- newIORef (0 :: Int)
      let succeeding :: RetryStatus -> NoLoggingT IO (Either () ())
          succeeding _ = liftIO $ do
            modifyIORef' attempts (+ 1)
            pure (Right ())
      r <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            Nothing
            Nothing
            (limitRetries 10)
            describeFault
            succeeding
      r `shouldBe` Right ()
      readIORef attempts `shouldReturn` 1

    it "stops at a result that does not say the dependency is faulty, and leaves the breaker closed" $ do
      -- A 4xx-shaped failure: an error the dependency answered with, which is
      -- neither worth retrying nor a reason to open the breaker.
      attempts <- newIORef (0 :: Int)
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 3,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
      r <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            (Just breaker)
            Nothing
            (limitRetries 10)
            (const Nothing)
            (countingFailure attempts)
      r `shouldBe` Left (CircuitBreakerErrorUnderlying ())
      readIORef attempts `shouldReturn` 1
      readCircuitBreakerState breaker `shouldReturn` CircuitStateClosed 0

    -- The failure budget remembers a failure that a later attempt made up
    -- for, and can report its dependency as unwell because of it, so that
    -- failure has to reach the log too, naming the dependency the breaker
    -- guards.
    it "logs every faulty attempt at warn, naming the dependency, including the ones a retry made up for" $ do
      attempts <- newIORef (0 :: Int)
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 5,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
      let failTwiceThenSucceed :: RetryStatus -> WriterLoggingT IO (Either () ())
          failTwiceThenSucceed _ = liftIO $ do
            soFar <- atomicModifyIORef' attempts (\n -> (n + 1, n))
            pure (if soFar < 2 then Left () else Right ())
      (r, logs) <-
        runWriterLoggingT
          (retryingWithCircuitBreaker (Just breaker) Nothing (limitRetries 10) describeFault failTwiceThenSucceed)
      r `shouldBe` Right ()
      [(level, fromLogStr msg) | (_, _, level, msg) <- logs]
        `shouldBe` [ (LevelWarn, "Request attempt 1 to \"test\" failed: failed"),
                     (LevelWarn, "Request attempt 2 to \"test\" failed: failed")
                   ]

    it "stops on success and clears the failures the earlier attempts counted" $ do
      attempts <- newIORef (0 :: Int)
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 5,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
      let failTwiceThenSucceed :: RetryStatus -> NoLoggingT IO (Either () ())
          failTwiceThenSucceed _ = liftIO $ do
            soFar <- atomicModifyIORef' attempts (\n -> (n + 1, n))
            pure (if soFar < 2 then Left () else Right ())
      r <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            (Just breaker)
            Nothing
            (limitRetries 10)
            describeFault
            failTwiceThenSucceed
      r `shouldBe` Right ()
      readIORef attempts `shouldReturn` 3
      readCircuitBreakerState breaker `shouldReturn` CircuitStateClosed 0

    it "makes one attempt as the half-open probe and does not retry past it" $ do
      -- A probe that fails re-opens the breaker, so retrying would only be
      -- rejected: a sustained outage costs one request per cooldown however
      -- large the retry budget is.
      attempts <- newIORef (0 :: Int)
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
      _ <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            (Just breaker)
            Nothing
            (limitRetries 0)
            describeFault
            (countingFailure attempts)
      readIORef attempts `shouldReturn` 1

      pastShortReset
      r <-
        runNoLoggingT $
          retryingWithCircuitBreaker
            (Just breaker)
            Nothing
            (limitRetries 10)
            describeFault
            (countingFailure attempts)
      r `shouldBe` Left (CircuitBreakerErrorUnderlying ())
      readIORef attempts `shouldReturn` 2

    it "lets an attempt's exception propagate uncounted rather than retrying it" $ do
      -- Errors arrive in-band on every path that uses this, so a throw means
      -- something unforeseen: it is not evidence about the dependency, and the
      -- loop must not spend another attempt on it either. Threshold 1, so a
      -- counted failure would show up as the next call being rejected.
      attempts <- newIORef (0 :: Int)
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 1,
                    circuitBreakerSettingsResetTimeout = 3600
                  }
              )
          )
      let throwing :: RetryStatus -> NoLoggingT IO (Either () ())
          throwing _ = liftIO $ do
            modifyIORef' attempts (+ 1)
            throwIO (userError "boom")
      thrown <-
        try (runNoLoggingT (retryingWithCircuitBreaker (Just breaker) Nothing (limitRetries 10) describeFault throwing))
      case thrown of
        Left (_ :: IOException) -> pure ()
        Right r -> expectationFailure (unwords ["expected the exception to be rethrown, got", show r])
      -- One attempt, not eleven: the throw ended the loop.
      readIORef attempts `shouldReturn` 1

      -- Uncounted, so the breaker is still taking traffic. The half-open probe
      -- it would have left in flight is bounded by the reset timeout, so a
      -- throw cannot wedge it either.
      next <-
        runNoLoggingT (retryingWithCircuitBreaker (Just breaker) Nothing (limitRetries 0) describeFault (countingFailure attempts))
      next `shouldBe` Left (CircuitBreakerErrorUnderlying ())
      readIORef attempts `shouldReturn` 2

  describe "GenValid Attempts" $
    genValidSpec @Attempts

  describe "limitAttempts" $
    it "lets a call make exactly that many requests" $
      -- 'limitRetries' counts retries after the first attempt and 'Attempts'
      -- counts requests, so the two differ by one. Bounded well below the
      -- simulation's ceiling, so what is counted is the policy's own limit.
      forAll (choose (1, 32)) $ \attempts -> do
        delays <- simulatePolicy 64 (limitAttempts (Attempts attempts))
        let requests = 1 + length [() | (_, Just _) <- delays]
        requests `shouldBe` wordToInt attempts

  describe "defaultAttempts" $ do
    it "is valid" $
      shouldBeValid defaultAttempts
    -- One fewer than a default breaker's threshold, so that one request cannot
    -- open a default breaker alone.
    it "is one fewer than the default failure threshold" $
      unAttempts defaultAttempts + 1 `shouldBe` circuitBreakerSettingsFailureThreshold defaultCircuitBreakerSettings

  describe "Validity Attempts" $ do
    it "accepts a single attempt" $
      shouldBeValid (Attempts 1)
    it "refuses zero attempts" $
      shouldBeInvalid (Attempts 0)
