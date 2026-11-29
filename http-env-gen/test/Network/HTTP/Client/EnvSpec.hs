{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Network.HTTP.Client.EnvSpec (spec) where

import Control.CircuitBreaker
import Control.Concurrent.TokenLimiter.Concurrent
  ( TokenLimitConfig (..),
    makeTokenLimiter,
  )
import Control.FailureBudget
import Control.Monad.Logger.CallStack (LogLevel (LevelInfo, LevelWarn), runLoggingT, runNoLoggingT)
import Control.Retry (limitRetries)
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.IORef
import Data.Maybe (isNothing)
import qualified Data.Sequence as Seq
import Network.HTTP.Client
import Network.HTTP.Client.Env
import Network.HTTP.Client.LogPolicy (defaultLogPolicy)
import Network.HTTP.Types (status503)
import Network.Wai (responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import System.Timeout (timeout)
import Test.Syd

-- These tests make real HTTP calls, either to an unreachable local port
-- (connection refused is immediate) or to a real local server, so there is no
-- mocking: the failures are genuine.
spec :: Spec
spec = do
  describe "httpEnvResetTimeout" $ do
    it "is the reset timeout of the env's breaker" $ do
      man <- newManager defaultManagerSettings
      breaker <-
        runNoLoggingT
          ( newCircuitBreaker
              "test"
              ( CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 2,
                    circuitBreakerSettingsResetTimeout = 1234
                  }
              )
          )
      httpEnvResetTimeout
        HttpEnv
          { httpEnvManager = man,
            httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 0),
            httpEnvCircuitBreaker = Just breaker,
            httpEnvFailureBudget = Nothing,
            httpEnvTokenLimiter = Nothing,
            httpEnvLogPolicy = defaultLogPolicy
          }
        `shouldBe` 1234
    it "is the default reset timeout without a breaker" $ do
      man <- newManager defaultManagerSettings
      httpEnvResetTimeout
        HttpEnv
          { httpEnvManager = man,
            httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 0),
            httpEnvCircuitBreaker = Nothing,
            httpEnvFailureBudget = Nothing,
            httpEnvTokenLimiter = Nothing,
            httpEnvLogPolicy = defaultLogPolicy
          }
        `shouldBe` circuitBreakerSettingsResetTimeout defaultCircuitBreakerSettings

  describe "httpCall" $ do
    it "surfaces a connection failure when there is no circuit breaker" $ do
      man <- newManager defaultManagerSettings
      req <- parseRequest "http://127.0.0.1:1/"
      let env =
            HttpEnv
              { httpEnvManager = man,
                httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 0),
                httpEnvCircuitBreaker = Nothing,
                httpEnvFailureBudget = Nothing,
                httpEnvTokenLimiter = Nothing,
                httpEnvLogPolicy = defaultLogPolicy
              }
      r <- runNoLoggingT (httpCall env req)
      r `shouldSatisfy` isLeft

    -- A failed attempt that a retry makes up for still counts against the
    -- breaker, and an application may report that breaker to people.
    -- Its log line is the only record of what that failure was.
    it "logs every attempt that fails to connect at warn, including the ones it retries" $ do
      man <- newManager defaultManagerSettings
      req <- parseRequest "http://127.0.0.1:1/"
      let env =
            HttpEnv
              { httpEnvManager = man,
                httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 1),
                httpEnvCircuitBreaker = Nothing,
                httpEnvFailureBudget = Nothing,
                httpEnvTokenLimiter = Nothing,
                httpEnvLogPolicy = defaultLogPolicy
              }
      logsRef <- newIORef Seq.empty
      let captureLogger _loc _source level _msg =
            atomicModifyIORef' logsRef (\logs -> (logs Seq.|> level, ()))
      _ <- runLoggingT (httpCall env req) captureLogger
      -- Each attempt announces itself at info, and the retry announces itself at
      -- warn before it goes out.
      toList <$> readIORef logsRef
        `shouldReturn` [LevelInfo, LevelWarn, LevelWarn, LevelInfo, LevelWarn]

    it "counts each failed attempt against the failure budget" $ do
      man <- newManager defaultManagerSettings
      budget <- newFailureBudget defaultFailureBudgetSettings
      req <- parseRequest "http://127.0.0.1:1/"
      let env =
            HttpEnv
              { httpEnvManager = man,
                httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 1),
                httpEnvCircuitBreaker = Nothing,
                httpEnvFailureBudget = Just budget,
                httpEnvTokenLimiter = Nothing,
                httpEnvLogPolicy = defaultLogPolicy
              }
      _ <- runNoLoggingT (httpCall env req)
      peekHttpEnv env
        `shouldReturn` HttpEnvReport
          { httpEnvReportCircuit = Nothing,
            httpEnvReportFailureBudget =
              Just
                FailureBudgetReport
                  { failureBudgetReportFailures = 2,
                    failureBudgetReportStatus = FailureBudgetStatusWithin
                  }
          }

    it "trips the circuit breaker after repeated connection failures, then fails fast" $ do
      man <- newManager defaultManagerSettings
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
      req <- parseRequest "http://127.0.0.1:1/"
      let env =
            HttpEnv
              { httpEnvManager = man,
                httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 0),
                httpEnvCircuitBreaker = Just breaker,
                httpEnvFailureBudget = Nothing,
                httpEnvTokenLimiter = Nothing,
                httpEnvLogPolicy = defaultLogPolicy
              }
      (r1, r2, r3) <- runNoLoggingT $ do
        a <- httpCall env req
        b <- httpCall env req
        c <- httpCall env req
        pure (a, b, c)
      -- The first two are real connection failures that the breaker counts.
      r1 `shouldSatisfy` isLeft
      r2 `shouldSatisfy` isLeft
      -- The threshold (2) is reached, so the third fails fast with the breaker's
      -- own error rather than another connection attempt.
      r3 `shouldSatisfy` \case
        Left CircuitBreakerErrorOpen -> True
        _ -> False

    -- The threshold is a number of requests, so a retry budget larger than it
    -- cannot outrun it. A breaker that counted whole retried calls instead would
    -- let one caller spend its entire budget, and every backoff in it, against a
    -- dependency that is already known to be down.
    it "counts each attempt against the breaker, so a retry budget cannot outrun the threshold" $ do
      man <- newManager defaultManagerSettings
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
      served <- newIORef (0 :: Int)
      -- A 503 is what the retry policy retries and what the breaker counts, so
      -- every attempt the breaker admits reaches the server and is counted.
      let application _ respond = do
            atomicModifyIORef' served (\n -> (n + 1, ()))
            respond (responseLBS status503 [] "unavailable")
      Warp.testWithApplication (pure application) $ \servedPort -> do
        req <- parseRequest (concat ["http://127.0.0.1:", show servedPort, "/"])
        let env =
              HttpEnv
                { httpEnvManager = man,
                  -- Eleven attempts per call: far more than the threshold, so the
                  -- threshold is what has to stop the call.
                  httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 10),
                  httpEnvCircuitBreaker = Just breaker,
                  httpEnvFailureBudget = Nothing,
                  httpEnvTokenLimiter = Nothing,
                  httpEnvLogPolicy = defaultLogPolicy
                }
        r1 <- runNoLoggingT (httpCall env req)
        context "requests the dependency was asked to serve before the breaker opened" $
          readIORef served `shouldReturn` 3
        -- The call was attempted, so it reports what the dependency did rather
        -- than the breaker's own fast-fail.
        case r1 of
          Right response -> responseStatus response `shouldBe` status503
          Left CircuitBreakerErrorOpen -> expectationFailure "the call was attempted, so it must not report the breaker's fast-fail"
          Left (CircuitBreakerErrorUnderlying e) -> expectationFailure (unwords ["expected the server's own 503, got", show e])

        -- The breaker is open now, so the next call is not attempted at all.
        r2 <- runNoLoggingT (httpCall env req)
        context "requests after the breaker opened" $
          readIORef served `shouldReturn` 3
        r2 `shouldSatisfy` \case
          Left CircuitBreakerErrorOpen -> True
          _ -> False

    it "waits on the token limiter before attempting the request" $ do
      man <- newManager defaultManagerSettings
      req <- parseRequest "http://127.0.0.1:1/"
      -- A limiter that never grants a token: the call must block on it, so it
      -- never reaches even the (already unreachable) request and never returns.
      limiter <-
        makeTokenLimiter
          TokenLimitConfig
            { tokenLimitConfigInitialTokens = 0,
              tokenLimitConfigMaxTokens = 0,
              tokenLimitConfigTokensPerSecond = 0
            }
      let env =
            HttpEnv
              { httpEnvManager = man,
                httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 0),
                httpEnvCircuitBreaker = Nothing,
                httpEnvFailureBudget = Nothing,
                httpEnvTokenLimiter = Just limiter,
                httpEnvLogPolicy = defaultLogPolicy
              }
      result <- timeout 200000 (runNoLoggingT (httpCall env req))
      result `shouldSatisfy` isNothing
