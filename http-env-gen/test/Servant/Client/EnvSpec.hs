{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Servant.Client.EnvSpec (spec) where

import Control.CircuitBreaker
import Control.Concurrent.TokenLimiter.Concurrent
  ( TokenLimitConfig (..),
    makeTokenLimiter,
  )
import Control.FailureBudget
import Control.Monad.Logger.CallStack (LogLevel (..), runNoLoggingT, runWriterLoggingT)
import Control.Retry (limitRetries)
import Data.Foldable (toList)
import Data.IORef
import Data.Maybe (isNothing)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Network.HTTP.Client (defaultManagerSettings, newManager)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Client.Env
import Network.HTTP.Client.LogPolicy
import Network.HTTP.Types (Status, status200, status404, status503)
import Network.Wai (Application, responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import Servant.API (Get, JSON)
import Servant.Client (BaseUrl (..), ClientError (..), ClientM, Scheme (Http), client, responseHeaders)
import Servant.Client.Env
import qualified Servant.Client.Streaming as Streaming
import System.Timeout (timeout)
import Test.Syd

type NumberAPI = Get '[JSON] Int

-- These make real calls to a real local server, so the failures are genuine.
spec :: Spec
spec = do
  let numberClient :: ClientM Int
      numberClient = client (Proxy @NumberAPI)
  let streamingNumberClient :: Streaming.ClientM Int
      streamingNumberClient = Streaming.client (Proxy @NumberAPI)

  -- Answers every request with the given status, counting the requests.
  let serving :: IORef Int -> Status -> Application
      serving served status _ respond = do
        atomicModifyIORef' served (\n -> (n + 1, ()))
        respond $
          responseLBS
            status
            [("Content-Type", "application/json"), ("X-Api-Key", "wnxczrmtabdywlrw")]
            "1"

  let withServer :: Status -> (IORef Int -> BaseUrl -> IO ()) -> IO ()
      withServer status act = do
        served <- newIORef 0
        Warp.testWithApplication (pure (serving served status)) $ \port ->
          act served (BaseUrl Http "127.0.0.1" port "")

  let apiKeyPolicy :: LogPolicy
      apiKeyPolicy =
        defaultLogPolicy
          { logPolicyHeadersToRedact = Set.insert "X-Api-Key" defaultHeadersToRedact
          }

  let newEnv :: Word -> Int -> IO HttpEnv
      newEnv threshold retries = do
        man <- newManager defaultManagerSettings
        budget <-
          newFailureBudget
            FailureBudgetSettings
              { failureBudgetSettingsFailures = 100,
                failureBudgetSettingsWindow = 3600
              }
        breaker <-
          runNoLoggingT
            ( newCircuitBreaker
                "test"
                ( CircuitBreakerSettings
                    { circuitBreakerSettingsFailureThreshold = threshold,
                      circuitBreakerSettingsResetTimeout = 3600
                    }
                )
            )
        pure
          HttpEnv
            { httpEnvManager = man,
              httpEnvRetryPolicy = HttpRetryPolicy (limitRetries retries),
              httpEnvCircuitBreaker = Just breaker,
              httpEnvFailureBudget = Just budget,
              httpEnvTokenLimiter = Nothing,
              httpEnvLogPolicy = apiKeyPolicy
            }

  describe "servantClientEnv" $ do
    it "calls the base URL it is given" $
      withServer status200 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        result <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) numberClient)
        result `shouldBe` Right 1

    it "retries as often as the http env's policy says" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 10 2
        _ <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) numberClient)
        readIORef served `shouldReturn` 3

    -- One dependency, one breaker, whichever client calls it.
    it "shares the http env's breaker" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 1 0
        _ <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) numberClient)
        request <- HTTP.parseRequest (concat ["http://127.0.0.1:", show (baseUrlPort baseUrl), "/"])
        result <- runNoLoggingT (httpCall httpEnv request)
        case result of
          Left CircuitBreakerErrorOpen -> pure ()
          _ -> expectationFailure "expected the breaker the servant call opened to reject the plain call"
        readIORef served `shouldReturn` 1

    -- Every failed request, the retried ones too, through the env the servant
    -- client was given.
    it "counts each failed request against the http env's failure budget" $
      withServer status503 $ \_ baseUrl -> do
        httpEnv <- newEnv 10 2
        let clientEnv = servantClientEnv httpEnv baseUrl (const LevelError)
        _ <- runNoLoggingT (callClient clientEnv numberClient)
        peekClientEnv clientEnv
          `shouldReturn` HttpEnvReport
            { httpEnvReportCircuit = Just CircuitReportClosed,
              httpEnvReportFailureBudget =
                Just
                  FailureBudgetReport
                    { failureBudgetReportFailures = 3,
                      failureBudgetReportStatus = FailureBudgetStatusWithin
                    }
            }

    it "scrubs with the http env's log policy" $
      withServer status404 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        result <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) numberClient)
        case result of
          Left (CircuitBreakerErrorUnderlying (FailureResponse _ response)) ->
            lookup "X-Api-Key" (toList (responseHeaders response)) `shouldBe` Just "<REDACTED>"
          _ -> expectationFailure "expected the server's own 404"

    it "logs a failure at the level it is given" $
      withServer status404 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        (_, logs) <- runWriterLoggingT (callClient (servantClientEnv httpEnv baseUrl (const (LevelOther "chosen"))) numberClient)
        [() | (_, _, LevelOther "chosen", _) <- logs] `shouldBe` [()]

    it "waits on the http env's token limiter" $
      withServer status200 $ \served baseUrl -> do
        httpEnv <- newEnv 5 0
        limiter <-
          makeTokenLimiter
            TokenLimitConfig
              { tokenLimitConfigInitialTokens = 1,
                tokenLimitConfigMaxTokens = 1,
                tokenLimitConfigTokensPerSecond = 0
              }
        let clientEnv = servantClientEnv httpEnv {httpEnvTokenLimiter = Just limiter} baseUrl (const LevelError)
        runNoLoggingT (callClient clientEnv numberClient) `shouldReturn` Right 1
        -- The one token is spent, so the next call waits for ever.
        result <- timeout 200000 (runNoLoggingT (callClient clientEnv numberClient))
        isNothing result `shouldBe` True
        readIORef served `shouldReturn` 1

  describe "callStreamingClient" $ do
    it "calls the base URL" $
      withServer status200 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        result <- runNoLoggingT (callStreamingClient (servantClientEnv httpEnv baseUrl (const LevelError)) streamingNumberClient)
        result `shouldBe` Right 1

    it "goes through the breaker" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 1 0
        let clientEnv = servantClientEnv httpEnv baseUrl (const LevelError)
        _ <- runNoLoggingT (callStreamingClient clientEnv streamingNumberClient)
        result <- runNoLoggingT (callStreamingClient clientEnv streamingNumberClient)
        result `shouldBe` Left CircuitBreakerErrorOpen
        readIORef served `shouldReturn` 1

    it "counts each failed request against the failure budget" $
      withServer status503 $ \_ baseUrl -> do
        httpEnv <- newEnv 10 2
        let clientEnv = servantClientEnv httpEnv baseUrl (const LevelError)
        _ <- runNoLoggingT (callStreamingClient clientEnv streamingNumberClient)
        fmap failureBudgetReportFailures . httpEnvReportFailureBudget <$> peekHttpEnv httpEnv
          `shouldReturn` Just 3

    it "logs a failure at the level it is given" $
      withServer status404 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        (_, logs) <- runWriterLoggingT (callStreamingClient (servantClientEnv httpEnv baseUrl (const (LevelOther "chosen"))) streamingNumberClient)
        [() | (_, _, LevelOther "chosen", _) <- logs] `shouldBe` [()]

    it "waits on the token limiter" $
      withServer status200 $ \served baseUrl -> do
        httpEnv <- newEnv 5 0
        limiter <-
          makeTokenLimiter
            TokenLimitConfig
              { tokenLimitConfigInitialTokens = 1,
                tokenLimitConfigMaxTokens = 1,
                tokenLimitConfigTokensPerSecond = 0
              }
        let clientEnv = servantClientEnv httpEnv {httpEnvTokenLimiter = Just limiter} baseUrl (const LevelError)
        runNoLoggingT (callStreamingClient clientEnv streamingNumberClient) `shouldReturn` Right 1
        result <- timeout 200000 (runNoLoggingT (callStreamingClient clientEnv streamingNumberClient))
        isNothing result `shouldBe` True
        readIORef served `shouldReturn` 1
