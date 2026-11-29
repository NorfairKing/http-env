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
      r1 `shouldSatisfy` isLeft
      r2 `shouldSatisfy` isLeft
      r3 `shouldSatisfy` \case
        Left CircuitBreakerErrorOpen -> True
        _ -> False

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
      let application _ respond = do
            atomicModifyIORef' served (\n -> (n + 1, ()))
            respond (responseLBS status503 [] "unavailable")
      Warp.testWithApplication (pure application) $ \servedPort -> do
        req <- parseRequest (concat ["http://127.0.0.1:", show servedPort, "/"])
        let env =
              HttpEnv
                { httpEnvManager = man,
                  httpEnvRetryPolicy = HttpRetryPolicy (limitRetries 10),
                  httpEnvCircuitBreaker = Just breaker,
                  httpEnvFailureBudget = Nothing,
                  httpEnvTokenLimiter = Nothing,
                  httpEnvLogPolicy = defaultLogPolicy
                }
        r1 <- runNoLoggingT (httpCall env req)
        context "requests the dependency was asked to serve before the breaker opened" $
          readIORef served `shouldReturn` 3
        case r1 of
          Right response -> responseStatus response `shouldBe` status503
          Left CircuitBreakerErrorOpen -> expectationFailure "the call was attempted, so it must not report the breaker's fast-fail"
          Left (CircuitBreakerErrorUnderlying e) -> expectationFailure (unwords ["expected the server's own 503, got", show e])

        r2 <- runNoLoggingT (httpCall env req)
        context "requests after the breaker opened" $
          readIORef served `shouldReturn` 3
        r2 `shouldSatisfy` \case
          Left CircuitBreakerErrorOpen -> True
          _ -> False

    it "waits on the token limiter before attempting the request" $ do
      man <- newManager defaultManagerSettings
      req <- parseRequest "http://127.0.0.1:1/"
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
