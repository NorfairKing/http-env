{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Network.HTTP.Env.OptParseSpec (spec) where

import Control.Monad.Logger.CallStack (runNoLoggingT)
import Control.Retry (simulatePolicy)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (isInfixOf)
import qualified Data.Set as Set
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), defaultManagerSettings, newManager, parseUrlThrow, responseHeaders)
import Network.HTTP.Env.CircuitBreaker
import Network.HTTP.Env.CircuitBreaker.Retry (Attempts (..))
import Network.HTTP.Env.FailureBudget
import Network.HTTP.Env.HttpClient (HttpEnv (..), HttpEnvError (..), HttpEnvReport (..), httpCall, peekHttpEnv)
import Network.HTTP.Env.LogPolicy (LogPolicy (..), defaultHeadersToLog, defaultLogPolicy)
import Network.HTTP.Env.Numeric (wordToInt)
import Network.HTTP.Env.OptParse
import Network.HTTP.Env.OptParse.Gen ()
import Network.HTTP.Env.RateLimit (RateLimitHeaders (..))
import Network.HTTP.Env.RateLimit.Gen ()
import Network.HTTP.Types (status404, status504)
import Network.Wai (responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import OptEnvConf (settingsParser)
import OptEnvConf.Args (parseArgs)
import qualified OptEnvConf.EnvMap as EnvMap
import OptEnvConf.Test (allCapabilities, goldenParserReferenceDocumentationSpec, goldenSettingsReferenceDocumentationSpec, runParserOn)
import Test.QuickCheck (choose, forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "GenValid" $ do
    genValidSpec @BackoffSettings
    genValidSpec @BackoffOverrides
    genValidSpec @RateLimitHeaders
    genValidSpec @HttpEnvSettings
    genValidSpec @HttpEnvOverrides
    genValidSpec @CircuitBreakerOverrides
    genValidSpec @FailureBudgetOverrides

  describe "HttpEnvOverrides" $ do
    let parseResultFromConf conf = runParserOn allCapabilities Nothing (httpEnvOverridesParser noHttpEnvOverrides) (parseArgs []) EnvMap.empty (Just (KeyMap.fromList conf))
    let parseFromConf :: [(KeyMap.Key, JSON.Value)] -> IO HttpEnvOverrides
        parseFromConf conf =
          parseResultFromConf conf >>= \case
            Left errors -> expectationFailure (show errors)
            Right parsed -> pure parsed
    let parseErrorsFromConf :: [(KeyMap.Key, JSON.Value)] -> IO String
        parseErrorsFromConf conf =
          parseResultFromConf conf >>= \case
            Left errors -> pure (show errors)
            Right parsed -> expectationFailure (unwords ["expected it to be refused, but it parsed to", show parsed])
    it "overrides nothing when nothing is configured" $
      parseFromConf [] `shouldReturn` noHttpEnvOverrides
    it "reads every field from a configuration file" $
      parseFromConf
        [ ("attempts-per-request", JSON.Number 7),
          ("backoff", JSON.object [("base", JSON.String "2s"), ("max-delay", JSON.String "10s"), ("max-total-delay", JSON.String "20s")]),
          ("circuit-breaker", JSON.object [("failure-threshold", JSON.Number 9), ("reset-timeout", JSON.String "0.5s")]),
          ("failure-budget", JSON.object [("failures", JSON.Number 3), ("window", JSON.String "10m")]),
          ("rate-limit-headers", JSON.String "x-ratelimit")
        ]
        `shouldReturn` HttpEnvOverrides
          { httpEnvOverridesAttemptsPerRequest = Just (Attempts 7),
            httpEnvOverridesBackoff =
              BackoffOverrides
                { backoffOverridesBase = Just 2,
                  backoffOverridesMaxDelay = Just 10,
                  backoffOverridesMaxTotalDelay = Just 20
                },
            httpEnvOverridesCircuitBreaker =
              CircuitBreakerOverrides
                { circuitBreakerOverridesFailureThreshold = Just 9,
                  circuitBreakerOverridesResetTimeout = Just 0.5
                },
            httpEnvOverridesFailureBudget =
              FailureBudgetOverrides
                { failureBudgetOverridesFailures = Just 3,
                  failureBudgetOverridesWindow = Just 600
                },
            httpEnvOverridesRateLimitHeaders = Just (Just RateLimitHeadersXRateLimit)
          }
    let refuses :: KeyMap.Key -> JSON.Value -> String -> Spec
        refuses key value reason =
          it (unwords ["refuses", show value, "for", show key]) $ do
            errors <- parseErrorsFromConf [(key, value)]
            errors `shouldSatisfy` isInfixOf reason
    refuses "attempts-per-request" (JSON.Number 0) "a call must be allowed at least one request"
    let refusesOnTheCommandLine :: [String] -> Spec
        refusesOnTheCommandLine args =
          it (unwords ["refuses", show args]) $ do
            result <- runParserOn allCapabilities Nothing (httpEnvOverridesParser noHttpEnvOverrides) (parseArgs args) EnvMap.empty Nothing
            case result of
              Left _ -> pure ()
              Right parsed -> expectationFailure (unwords ["expected it to be refused, but it parsed to", show parsed])
    it "reads a count on the command line" $ do
      result <- runParserOn allCapabilities Nothing (httpEnvOverridesParser noHttpEnvOverrides) (parseArgs ["--attempts-per-request", "3"]) EnvMap.empty Nothing
      case result of
        Left errors -> expectationFailure (show errors)
        Right parsed -> httpEnvOverridesAttemptsPerRequest parsed `shouldBe` Just (Attempts 3)
    it "says which count it cannot read" $ do
      result <- runParserOn allCapabilities Nothing (httpEnvOverridesParser noHttpEnvOverrides) (parseArgs ["--attempts-per-request", "-1"]) EnvMap.empty Nothing
      case result of
        Left errors -> show errors `shouldSatisfy` isInfixOf "not a count: \\\"-1\\\""
        Right parsed -> expectationFailure (show parsed)
    refusesOnTheCommandLine ["--attempts-per-request", "-1"]
    refusesOnTheCommandLine ["--circuit-breaker-failure-threshold", "-1"]
    refusesOnTheCommandLine ["--failure-budget-failures", "-1"]
    refusesOnTheCommandLine ["--attempts-per-request", "18446744073709551617"]
    refusesOnTheCommandLine ["--attempts-per-request", "9223372036854775808"]
    refusesOnTheCommandLine ["--failure-budget-failures", "9223372036854775808"]
    refuses "backoff" (JSON.object [("base", JSON.String "0s")]) "the backoff base must be positive"
    refuses "backoff" (JSON.object [("max-delay", JSON.String "0s")]) "the longest wait must be positive"
    refuses "backoff" (JSON.object [("max-total-delay", JSON.String "0s")]) "the longest total wait must be positive"
    refuses "circuit-breaker" (JSON.object [("failure-threshold", JSON.Number 0)]) "the circuit-breaker failure threshold must be at least 1"
    refuses "circuit-breaker" (JSON.object [("reset-timeout", JSON.String "0s")]) "the circuit-breaker reset timeout must be positive"
    refuses "failure-budget" (JSON.object [("failures", JSON.Number 0)]) "the failure budget must allow at least one failure"
    refuses "failure-budget" (JSON.object [("window", JSON.String "0s")]) "the failure budget window must be positive"
    refuses "rate-limit-headers" (JSON.String "github") "unknown rate-limit headers: \\\"github\\\""
    it "reads none as no rate-limit headers" $
      parseFromConf [("rate-limit-headers", JSON.String "none")]
        `shouldReturn` noHttpEnvOverrides {httpEnvOverridesRateLimitHeaders = Just Nothing}
    it "accepts one for every count" $
      parseFromConf
        [ ("attempts-per-request", JSON.Number 1),
          ("circuit-breaker", JSON.object [("failure-threshold", JSON.Number 1)]),
          ("failure-budget", JSON.object [("failures", JSON.Number 1)])
        ]
        `shouldReturn` noHttpEnvOverrides
          { httpEnvOverridesAttemptsPerRequest = Just (Attempts 1),
            httpEnvOverridesCircuitBreaker = (httpEnvOverridesCircuitBreaker noHttpEnvOverrides) {circuitBreakerOverridesFailureThreshold = Just 1},
            httpEnvOverridesFailureBudget = (httpEnvOverridesFailureBudget noHttpEnvOverrides) {failureBudgetOverridesFailures = Just 1}
          }
    goldenParserReferenceDocumentationSpec (httpEnvOverridesParser noHttpEnvOverrides) "test_resources/http-settings.txt" "example"

  describe "applyHttpEnvOverrides" $ do
    it "changes nothing when it overrides nothing" $
      forAllValid $ \settings ->
        applyHttpEnvOverrides noHttpEnvOverrides settings `shouldBe` settings
    it "sets every field it is given" $
      forAllValid $ \settings ->
        applyHttpEnvOverrides
          HttpEnvOverrides
            { httpEnvOverridesAttemptsPerRequest = Just (Attempts 7),
              httpEnvOverridesBackoff =
                BackoffOverrides
                  { backoffOverridesBase = Just 2,
                    backoffOverridesMaxDelay = Just 10,
                    backoffOverridesMaxTotalDelay = Just 20
                  },
              httpEnvOverridesCircuitBreaker =
                CircuitBreakerOverrides
                  { circuitBreakerOverridesFailureThreshold = Just 9,
                    circuitBreakerOverridesResetTimeout = Just 0.5
                  },
              httpEnvOverridesFailureBudget =
                FailureBudgetOverrides
                  { failureBudgetOverridesFailures = Just 3,
                    failureBudgetOverridesWindow = Just 600
                  },
              httpEnvOverridesRateLimitHeaders = Just (Just RateLimitHeadersRateLimitReset)
            }
          settings
          `shouldBe` HttpEnvSettings
            { httpEnvSettingsAttemptsPerRequest = Attempts 7,
              httpEnvSettingsBackoff =
                BackoffSettings
                  { backoffSettingsBase = 2,
                    backoffSettingsMaxDelay = 10,
                    backoffSettingsMaxTotalDelay = 20
                  },
              httpEnvSettingsCircuitBreaker =
                CircuitBreakerSettings
                  { circuitBreakerSettingsFailureThreshold = 9,
                    circuitBreakerSettingsResetTimeout = 0.5
                  },
              httpEnvSettingsFailureBudget =
                FailureBudgetSettings
                  { failureBudgetSettingsFailures = 3,
                    failureBudgetSettingsWindow = 600
                  },
              httpEnvSettingsRateLimitHeaders = Just RateLimitHeadersRateLimitReset
            }
    it "produces valid settings from valid ones" $
      forAllValid $ \overrides ->
        forAllValid $ \settings ->
          shouldBeValid (applyHttpEnvOverrides overrides settings)

  describe "resolveHttpEnvSettings" $ do
    it "gives the global settings to a dependency whose block sets nothing" $
      forAllValid $ \global ->
        resolveHttpEnvSettings global noHttpEnvOverrides `shouldBe` global
    it "gives a dependency whose block sets everything only what its block sets" $
      forAllValid $ \global ->
        forAllValid $ \own ->
          resolveHttpEnvSettings global (fullHttpEnvOverrides own) `shouldBe` own

  describe "HttpEnvSettings" $ do
    let parseResultFromConf conf = runParserOn allCapabilities Nothing (settingsParser @HttpEnvSettings) (parseArgs []) EnvMap.empty (Just (KeyMap.fromList conf))
    let parseFromConf :: [(KeyMap.Key, JSON.Value)] -> IO HttpEnvSettings
        parseFromConf conf =
          parseResultFromConf conf >>= \case
            Left errors -> expectationFailure (show errors)
            Right parsed -> pure parsed
    let parseErrorsFromConf :: [(KeyMap.Key, JSON.Value)] -> IO String
        parseErrorsFromConf conf =
          parseResultFromConf conf >>= \case
            Left errors -> pure (show errors)
            Right parsed -> expectationFailure (unwords ["expected it to be refused, but it parsed to", show parsed])
    it "defaults to the default settings" $
      parseFromConf [] `shouldReturn` defaultHttpEnvSettings
    it "reads a field from a configuration file and keeps the defaults of the others" $
      parseFromConf [("attempts-per-request", JSON.Number 7)]
        `shouldReturn` defaultHttpEnvSettings {httpEnvSettingsAttemptsPerRequest = Attempts 7}
    it "refuses an invalid field" $ do
      errors <- parseErrorsFromConf [("attempts-per-request", JSON.Number 0)]
      errors `shouldSatisfy` isInfixOf "a call must be allowed at least one request"
    goldenSettingsReferenceDocumentationSpec @HttpEnvSettings "test_resources/http-env-settings.txt" "example"

  describe "httpEnvOverridesParser" $ do
    let chosen =
          noHttpEnvOverrides
            { httpEnvOverridesAttemptsPerRequest = Just (Attempts 2),
              httpEnvOverridesBackoff = (httpEnvOverridesBackoff noHttpEnvOverrides) {backoffOverridesBase = Just 0.1},
              httpEnvOverridesRateLimitHeaders = Just (Just RateLimitHeadersXRateLimit)
            }
    let parseResultFromConf conf = runParserOn allCapabilities Nothing (httpEnvOverridesParser chosen) (parseArgs []) EnvMap.empty (Just (KeyMap.fromList conf))
    let parseFromConf :: [(KeyMap.Key, JSON.Value)] -> IO HttpEnvOverrides
        parseFromConf conf =
          parseResultFromConf conf >>= \case
            Left errors -> expectationFailure (show errors)
            Right parsed -> pure parsed
    let parseErrorsFromConf :: [(KeyMap.Key, JSON.Value)] -> IO String
        parseErrorsFromConf conf =
          parseResultFromConf conf >>= \case
            Left errors -> pure (show errors)
            Right parsed -> expectationFailure (unwords ["expected it to be refused, but it parsed to", show parsed])
    it "defaults to the application's choice" $
      parseFromConf [] `shouldReturn` chosen
    it "takes what the operator sets over the application's choice, and leaves the rest unset" $
      parseFromConf [("attempts-per-request", JSON.Number 3), ("failure-budget", JSON.object [("failures", JSON.Number 9)])]
        `shouldReturn` chosen
          { httpEnvOverridesAttemptsPerRequest = Just (Attempts 3),
            httpEnvOverridesFailureBudget = (httpEnvOverridesFailureBudget chosen) {failureBudgetOverridesFailures = Just 9}
          }
    it "checks a value the operator sets over the application's choice" $ do
      errors <- parseErrorsFromConf [("attempts-per-request", JSON.Number 0)]
      errors `shouldSatisfy` isInfixOf "a call must be allowed at least one request"

  describe "Validity HttpEnvOverrides" $ do
    it "accepts overrides of the smallest values that make sense" $
      shouldBeValid
        HttpEnvOverrides
          { httpEnvOverridesAttemptsPerRequest = Just (Attempts 1),
            httpEnvOverridesBackoff = (httpEnvOverridesBackoff noHttpEnvOverrides) {backoffOverridesBase = Just 0.000000000001},
            httpEnvOverridesCircuitBreaker =
              CircuitBreakerOverrides
                { circuitBreakerOverridesFailureThreshold = Just 1,
                  circuitBreakerOverridesResetTimeout = Just 0.000000000001
                },
            httpEnvOverridesFailureBudget =
              FailureBudgetOverrides
                { failureBudgetOverridesFailures = Just 1,
                  failureBudgetOverridesWindow = Just 0.000000000001
                },
            httpEnvOverridesRateLimitHeaders = Just Nothing
          }
    it "refuses a backoff base of zero" $
      shouldBeInvalid (httpEnvOverridesBackoff noHttpEnvOverrides) {backoffOverridesBase = Just 0}
    it "refuses a failure threshold of zero" $
      shouldBeInvalid (httpEnvOverridesCircuitBreaker noHttpEnvOverrides) {circuitBreakerOverridesFailureThreshold = Just 0}
    it "refuses a reset timeout of zero" $
      shouldBeInvalid (httpEnvOverridesCircuitBreaker noHttpEnvOverrides) {circuitBreakerOverridesResetTimeout = Just 0}
    it "refuses a failure budget of no failures" $
      shouldBeInvalid (httpEnvOverridesFailureBudget noHttpEnvOverrides) {failureBudgetOverridesFailures = Just 0}
    it "refuses a failure budget window of zero" $
      shouldBeInvalid (httpEnvOverridesFailureBudget noHttpEnvOverrides) {failureBudgetOverridesWindow = Just 0}

  describe "Validity BackoffSettings" $ do
    it "accepts the smallest durations that make sense" $
      shouldBeValid (BackoffSettings 0.000000000001 0.000000000001 0.000000000001)
    it "refuses a base of zero" $
      shouldBeInvalid defaultBackoffSettings {backoffSettingsBase = 0}
    it "refuses a longest wait of zero" $
      shouldBeInvalid defaultBackoffSettings {backoffSettingsMaxDelay = 0}
    it "refuses a longest total wait of zero" $
      shouldBeInvalid defaultBackoffSettings {backoffSettingsMaxTotalDelay = 0}

  describe "Validity BackoffOverrides" $ do
    it "refuses a longest wait of zero" $
      shouldBeInvalid (httpEnvOverridesBackoff noHttpEnvOverrides) {backoffOverridesMaxDelay = Just 0}
    it "refuses a longest total wait of zero" $
      shouldBeInvalid (httpEnvOverridesBackoff noHttpEnvOverrides) {backoffOverridesMaxTotalDelay = Just 0}

  describe "defaultBackoffSettings" $
    it "waits based on a second, at most 30s at a time and a minute in all" $
      defaultBackoffSettings
        `shouldBe` BackoffSettings
          { backoffSettingsBase = 1,
            backoffSettingsMaxDelay = 30,
            backoffSettingsMaxTotalDelay = 60
          }

  describe "backoffPolicy" $ do
    it "waits between half the base and the base before the first retry" $ do
      delays <- simulatePolicy 2 (backoffPolicy defaultBackoffSettings {backoffSettingsBase = 2})
      case [delay | (0, Just delay) <- delays] of
        [delay] -> delay `shouldSatisfy` (\d -> d >= 1_000_000 && d <= 2_000_000)
        _ -> expectationFailure (show delays)
    it "never waits longer than the longest wait" $ do
      delays <- simulatePolicy 8 (backoffPolicy (BackoffSettings 1 3 1000))
      [delay | (_, Just delay) <- delays] `shouldSatisfy` all (<= 3_000_000)
    it "makes no further attempt once the waits add up to the longest total" $ do
      delays <- simulatePolicy 8 (backoffPolicy (BackoffSettings 1 3 5))
      sum [delay | (_, Just delay) <- delays] `shouldSatisfy` (<= 5_000_000)
      [() | (_, Nothing) <- delays] `shouldSatisfy` (not . null)

  describe "defaultHttpEnvSettings" $
    it "is valid" $
      shouldBeValid defaultHttpEnvSettings

  let fastSettings =
        defaultHttpEnvSettings
          { httpEnvSettingsBackoff =
              defaultBackoffSettings
                { backoffSettingsBase = 0.000001,
                  backoffSettingsMaxDelay = 0.000001
                }
          }

  describe "newHttpEnv" $ do
    it "reads the rate-limit headers the settings choose" $ do
      man <- newManager defaultManagerSettings
      env <-
        runNoLoggingT $
          newHttpEnv (HttpEnvName "test") fastSettings {httpEnvSettingsRateLimitHeaders = Just RateLimitHeadersStructured} defaultLogPolicy man
      httpEnvRateLimitHeaders env `shouldBe` Just RateLimitHeadersStructured

    it "guards the env with a breaker of the given name" $ do
      man <- newManager defaultManagerSettings
      env <-
        runNoLoggingT $
          newHttpEnv (HttpEnvName "some-dependency") fastSettings defaultLogPolicy man
      fmap circuitBreakerName (httpEnvCircuitBreaker env) `shouldBe` Just "some-dependency"

    it "gives the env a failure budget with nothing in it" $ do
      man <- newManager defaultManagerSettings
      env <-
        runNoLoggingT $
          newHttpEnv (HttpEnvName "some-dependency") fastSettings defaultLogPolicy man
      peekHttpEnv env
        `shouldReturn` HttpEnvReport
          { httpEnvReportCircuit = Just CircuitReportClosed,
            httpEnvReportFailureBudget =
              Just
                FailureBudgetReport
                  { failureBudgetReportFailures = 0,
                    failureBudgetReportStatus = FailureBudgetStatusWithin
                  }
          }

    it "leaves a default breaker closed after one request whose every attempt fails" $ do
      man <- newManager defaultManagerSettings
      env <-
        runNoLoggingT $
          newHttpEnv (HttpEnvName "test") fastSettings defaultLogPolicy man
      let application _ respond = respond (responseLBS status504 [] "")
      Warp.testWithApplication (pure application) $ \port -> do
        request <- parseUrlThrow (concat ["http://127.0.0.1:", show port, "/"])
        _ <- runNoLoggingT (httpCall env request)
        fmap httpEnvReportCircuit (peekHttpEnv env) `shouldReturn` Just CircuitReportClosed

    it "caps the policy it builds at the attempts per request" $
      forAll (choose (1, 32)) $ \attempts -> do
        man <- newManager defaultManagerSettings
        env <-
          runNoLoggingT $
            newHttpEnv
              (HttpEnvName "test")
              fastSettings {httpEnvSettingsAttemptsPerRequest = Attempts attempts}
              defaultLogPolicy
              man
        delays <- simulatePolicy 64 (httpEnvRetryPolicy env)
        let requests = 1 + length [() | (_, Just _) <- delays]
        requests `shouldBe` wordToInt attempts

    it "scrubs the failures of its calls with the log policy it is given" $ do
      man <- newManager defaultManagerSettings
      let policy :: LogPolicy
          policy =
            defaultLogPolicy
              { logPolicyHeadersToLog = Set.insert "X-Kept" defaultHeadersToLog
              }
      env <-
        runNoLoggingT $
          newHttpEnv (HttpEnvName "test") fastSettings policy man
      let application _ respond = respond (responseLBS status404 [("X-Kept", "1")] "")
      Warp.testWithApplication (pure application) $ \port -> do
        request <- parseUrlThrow (concat ["http://127.0.0.1:", show port, "/"])
        result <- runNoLoggingT (httpCall env request)
        case result of
          Left (HttpEnvErrorFailed (HttpExceptionRequest _ (StatusCodeException response _))) ->
            lookup "X-Kept" (responseHeaders response) `shouldBe` Just "1"
          _ -> expectationFailure "expected the server's own 404"
