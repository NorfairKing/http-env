{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Network.HTTP.Env.Servant.ClientSpec (spec) where

import Control.Monad (replicateM_)
import Control.Monad.Logger.CallStack (LogLevel (..), runNoLoggingT, runWriterLoggingT)
import Control.Retry (limitRetries)
import Data.Foldable (toList)
import Data.IORef
import Data.Maybe (isNothing)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Time (NominalDiffTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Env.CircuitBreaker
import Network.HTTP.Env.FailureBudget
import Network.HTTP.Env.HttpClient
import Network.HTTP.Env.HttpClient.Retry (Repeatable (..))
import Network.HTTP.Env.LogPolicy
import Network.HTTP.Env.Pacing (newRequestLimiter, waitForRequest)
import Network.HTTP.Env.RateLimit (RateLimitHeaders (..), rateLimitMinimumWait)
import Network.HTTP.Env.Servant.Client
import Network.HTTP.Types (Header, Status, status200, status403, status404, status429, status503)
import Network.Wai (Application, responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import Servant.API (Get, JSON, Post)
import Servant.Client (BaseUrl (..), ClientError (..), ClientM, Scheme (Http), client, responseHeaders)
import qualified Servant.Client.Streaming as Streaming
import System.Timeout (timeout)
import Test.Syd

type NumberAPI = Get '[JSON] Int

type PostNumberAPI = Post '[JSON] Int

spec :: Spec
spec = do
  let numberClient :: ClientM Int
      numberClient = client (Proxy @NumberAPI)
  let postNumberClient :: ClientM Int
      postNumberClient = client (Proxy @PostNumberAPI)
  let streamingNumberClient :: Streaming.ClientM Int
      streamingNumberClient = Streaming.client (Proxy @NumberAPI)
  let streamingPostNumberClient :: Streaming.ClientM Int
      streamingPostNumberClient = Streaming.client (Proxy @PostNumberAPI)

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
              httpEnvRetryPolicy = limitRetries retries,
              httpEnvCircuitBreaker = Just breaker,
              httpEnvFailureBudget = Just budget,
              httpEnvRequestLimiter = Nothing,
              httpEnvLogPolicy = apiKeyPolicy,
              httpEnvRateLimitHeaders = Nothing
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

    it "shares the http env's breaker" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 1 0
        _ <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) numberClient)
        request <- HTTP.parseRequest (concat ["http://127.0.0.1:", show (baseUrlPort baseUrl), "/"])
        result <- runNoLoggingT (httpCall httpEnv request)
        case result of
          Left HttpEnvErrorCircuitOpen -> pure ()
          _ -> expectationFailure "expected the breaker the servant call opened to reject the plain call"
        readIORef served `shouldReturn` 1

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

    it "tells a spent quota apart, in the convention of the http env" $
      withServer status429 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        let clientEnv = servantClientEnv httpEnv {httpEnvRateLimitHeaders = Just RateLimitHeadersRateLimitReset} baseUrl (const LevelError)
        result <- runNoLoggingT (callClient clientEnv numberClient)
        case result of
          Left (HttpEnvErrorRateLimited quotaWait _) -> quotaWait `shouldBe` rateLimitMinimumWait
          _ -> expectationFailure "expected a spent quota"

    it "calls a 429 a failure without a convention to read it in" $
      withServer status429 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        result <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) numberClient)
        case result of
          Left (HttpEnvErrorFailed _) -> pure ()
          _ -> expectationFailure "expected a failure"

    it "scrubs with the http env's log policy" $
      withServer status404 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        result <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) numberClient)
        case result of
          Left (HttpEnvErrorFailed (FailureResponse _ response)) ->
            lookup "X-Api-Key" (toList (responseHeaders response)) `shouldBe` Just "<REDACTED>"
          _ -> expectationFailure "expected the server's own 404"

    it "logs a failure at the level it is given" $
      withServer status404 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        (_, logs) <- runWriterLoggingT (callClient (servantClientEnv httpEnv baseUrl (const (LevelOther "chosen"))) numberClient)
        [() | (_, _, LevelOther "chosen", _) <- logs] `shouldBe` [()]

    it "sends a POST again when it could not connect, since nothing was sent" $ do
      httpEnv <- newEnv 100 3
      (_, logs) <- runWriterLoggingT (callClient (servantClientEnv httpEnv (BaseUrl Http "127.0.0.1" 1 "") (const LevelError)) postNumberClient)
      length [() | (_, _, LevelWarn, _) <- logs] `shouldBe` 4

    it "does not send a POST again after a fault" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 100 3
        _ <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) postNumberClient)
        readIORef served `shouldReturn` 1

    it "sends a POST again after a fault when the call says it may" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 100 3
        _ <- runNoLoggingT (callClientWith RepeatableAlways (servantClientEnv httpEnv baseUrl (const LevelError)) postNumberClient)
        readIORef served `shouldReturn` 4

    it "sends a GET again after a fault" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 100 3
        _ <- runNoLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelError)) numberClient)
        readIORef served `shouldReturn` 4

    it "logs a failure it does not retry at no level but the one it is given" $
      withServer status404 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        (_, logs) <- runWriterLoggingT (callClient (servantClientEnv httpEnv baseUrl (const LevelDebug)) numberClient)
        [level | (_, _, level, _) <- logs] `shouldBe` [LevelDebug]

    it "answers that the breaker is open without waiting for the request limiter" $
      withServer status200 $ \served baseUrl -> do
        httpEnv <- newEnv 1 0
        _ <- runNoLoggingT (callClient (servantClientEnv httpEnv {httpEnvRetryPolicy = limitRetries 0} (BaseUrl Http "127.0.0.1" 1 "") (const LevelError)) numberClient)
        limiter <- newRequestLimiter 1
        replicateM_ 50 (waitForRequest limiter)
        result <- timeout 200000 (runNoLoggingT (callClient (servantClientEnv (withRequestLimiter limiter httpEnv) baseUrl (const LevelError)) numberClient))
        case result of
          Just (Left HttpEnvErrorCircuitOpen) -> pure ()
          _ -> expectationFailure "expected the breaker to answer at once"
        readIORef served `shouldReturn` 0

    it "waits on the http env's token limiter" $
      withServer status200 $ \served baseUrl -> do
        httpEnv <- newEnv 5 0
        limiter <- newRequestLimiter 1
        let clientEnv = servantClientEnv (withRequestLimiter limiter httpEnv) baseUrl (const LevelError)
        replicateM_ 50 (runNoLoggingT (callClient clientEnv numberClient) `shouldReturn` Right 1)
        result <- timeout 200000 (runNoLoggingT (callClient clientEnv numberClient))
        isNothing result `shouldBe` True
        readIORef served `shouldReturn` 50

  describe "clientErrorRateLimitWait" $ do
    let answering :: Status -> [Header] -> RateLimitHeaders -> IO (Either (HttpEnvError ClientError) Int)
        answering status headers convention = do
          let application _ respond = respond (responseLBS status (("Content-Type", "application/json") : headers) "1")
          Warp.testWithApplication (pure application) $ \serverPort -> do
            httpEnv <- newEnv 5 0
            let clientEnv = servantClientEnv httpEnv {httpEnvRateLimitHeaders = Just convention} (BaseUrl Http "127.0.0.1" serverPort "") (const LevelError)
            runNoLoggingT (callClient clientEnv numberClient)
    let waitOf :: Either (HttpEnvError ClientError) Int -> Maybe NominalDiffTime
        waitOf = \case
          Left (HttpEnvErrorRateLimited quotaWait _) -> Just quotaWait
          Left (HttpEnvErrorFailed _) -> Nothing
          Left HttpEnvErrorCircuitOpen -> Nothing
          Right _ -> Nothing
    it "reads the wait the headers ask for" $
      waitOf <$> answering status429 [("Retry-After", "120")] RateLimitHeadersRateLimitReset
        `shouldReturn` Just 125
    it "reads the reset in the convention of the env" $ do
      now <- getPOSIXTime
      let reset = TE.encodeUtf8 (Text.pack (show (round (now + 600) :: Int)))
      quotaWait <- waitOf <$> answering status429 [("RateLimit-Reset", reset)] RateLimitHeadersRateLimitReset
      quotaWait `shouldSatisfy` maybe False (> 300)
      xQuotaWait <- waitOf <$> answering status429 [("X-RateLimit-Reset", reset)] RateLimitHeadersXRateLimit
      xQuotaWait `shouldSatisfy` maybe False (> 300)

    it "reads a corroborated 403 in the convention that allows it" $
      waitOf <$> answering status403 [("X-RateLimit-Remaining", "0")] RateLimitHeadersXRateLimit
        `shouldReturn` Just rateLimitMinimumWait
    it "does not read a corroborated 403 in a convention that does not" $
      waitOf <$> answering status403 [("X-RateLimit-Remaining", "0")] RateLimitHeadersRateLimitReset
        `shouldReturn` Nothing
    it "does not read any other failure as a spent quota" $
      waitOf <$> answering status404 [("Retry-After", "120")] RateLimitHeadersRateLimitReset
        `shouldReturn` Nothing

  describe "callStreamingClient" $ do
    it "tells a spent quota apart" $
      withServer status429 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        let clientEnv = servantClientEnv httpEnv {httpEnvRateLimitHeaders = Just RateLimitHeadersRateLimitReset} baseUrl (const LevelError)
        result <- runNoLoggingT (callStreamingClient clientEnv streamingNumberClient)
        case result of
          Left (HttpEnvErrorRateLimited quotaWait _) -> quotaWait `shouldBe` rateLimitMinimumWait
          _ -> expectationFailure "expected a spent quota"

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
        result `shouldBe` Left HttpEnvErrorCircuitOpen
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

    it "does not send a POST again after a fault" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 100 3
        _ <- runNoLoggingT (callStreamingClient (servantClientEnv httpEnv baseUrl (const LevelError)) streamingPostNumberClient)
        readIORef served `shouldReturn` 1

    it "sends a POST again after a fault when the call says it may" $
      withServer status503 $ \served baseUrl -> do
        httpEnv <- newEnv 100 3
        _ <- runNoLoggingT (callStreamingClientWith RepeatableAlways (servantClientEnv httpEnv baseUrl (const LevelError)) streamingPostNumberClient)
        readIORef served `shouldReturn` 4

    it "logs a failure it does not retry at no level but the one it is given" $
      withServer status404 $ \_ baseUrl -> do
        httpEnv <- newEnv 5 0
        (_, logs) <- runWriterLoggingT (callStreamingClient (servantClientEnv httpEnv baseUrl (const LevelDebug)) streamingNumberClient)
        [level | (_, _, level, _) <- logs] `shouldBe` [LevelDebug]

    it "answers that the breaker is open without waiting for the request limiter" $
      withServer status200 $ \served baseUrl -> do
        httpEnv <- newEnv 1 0
        _ <- runNoLoggingT (callStreamingClient (servantClientEnv httpEnv {httpEnvRetryPolicy = limitRetries 0} (BaseUrl Http "127.0.0.1" 1 "") (const LevelError)) streamingNumberClient)
        limiter <- newRequestLimiter 1
        replicateM_ 50 (waitForRequest limiter)
        result <- timeout 200000 (runNoLoggingT (callStreamingClient (servantClientEnv (withRequestLimiter limiter httpEnv) baseUrl (const LevelError)) streamingNumberClient))
        case result of
          Just (Left HttpEnvErrorCircuitOpen) -> pure ()
          _ -> expectationFailure "expected the breaker to answer at once"
        readIORef served `shouldReturn` 0

    it "waits on the token limiter" $
      withServer status200 $ \served baseUrl -> do
        httpEnv <- newEnv 5 0
        limiter <- newRequestLimiter 1
        let clientEnv = servantClientEnv (withRequestLimiter limiter httpEnv) baseUrl (const LevelError)
        replicateM_ 50 (runNoLoggingT (callStreamingClient clientEnv streamingNumberClient) `shouldReturn` Right 1)
        result <- timeout 200000 (runNoLoggingT (callStreamingClient clientEnv streamingNumberClient))
        isNothing result `shouldBe` True
        readIORef served `shouldReturn` 50
