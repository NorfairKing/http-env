{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}

-- | Configuration for 'Network.HTTP.Client.Env.HttpEnv'.
--
-- Kept in its own module (rather than next to 'HttpEnv') so that the
-- 'opt-env-conf' dependency does not reach the modules that import the
-- runtime 'HttpEnv' alone.
--
-- Settings are hierarchical: one global block of 'HttpEnvSettings', with
-- defaults, shared by every dependency, and one block of 'HttpEnvOverrides'
-- per dependency, which an application places wherever that dependency is
-- configured.
-- A dependency's block defaults to the application's own choice for it, and
-- what neither sets comes from the global block.
-- Overrides are parsed as optional fields and applied after parsing, because
-- opt-env-conf cannot use one parsed value as another's default.
module Network.HTTP.Client.OptParse
  ( HttpEnvSettings (..),
    defaultHttpEnvSettings,
    Backoff (..),
    backoffPolicy,
    HttpEnvOverrides (..),
    noHttpEnvOverrides,
    applyHttpEnvOverrides,
    resolveHttpEnvSettings,
    httpEnvOverridesParser,
    fullHttpEnvOverrides,
    newHttpEnv,
  )
where

import Control.CircuitBreaker
import Control.CircuitBreaker.Retry (Attempts (..), defaultAttempts, limitAttempts)
import Control.FailureBudget
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Logger.CallStack (MonadLoggerIO)
import Control.Retry (RetryPolicyM, fullJitterBackoff)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Data.Validity
import Data.Validity.Time ()
import GHC.Generics (Generic)
import Network.HTTP.Client (Manager)
import Network.HTTP.Client.Env (HttpEnv (..), HttpRetryPolicy (..))
import Network.HTTP.Client.LogPolicy (LogPolicy)
import Network.HTTP.Client.OptParse.Duration (Duration (..), parseDuration, renderDurationParseError)
import OptEnvConf

-- | Everything about how one dependency is called that an operator may tune.
--
-- Plain data, so that what a process runs with can be printed.
-- What cannot be data, such as how a result is classified or how loudly an
-- error is logged, is an argument of the transport instead.
data HttpEnvSettings = HttpEnvSettings
  { httpEnvSettingsAttemptsPerRequest :: !Attempts,
    httpEnvSettingsBackoff :: !Backoff,
    httpEnvSettingsCircuitBreaker :: !CircuitBreakerSettings,
    httpEnvSettingsFailureBudget :: !FailureBudgetSettings
  }
  deriving (Show, Eq, Generic)

instance Validity HttpEnvSettings

-- | What a dependency is called with when the application chooses nothing
-- for it.
defaultHttpEnvSettings :: HttpEnvSettings
defaultHttpEnvSettings =
  HttpEnvSettings
    { httpEnvSettingsAttemptsPerRequest = defaultAttempts,
      httpEnvSettingsBackoff = BackoffFullJitter 1,
      httpEnvSettingsCircuitBreaker = defaultCircuitBreakerSettings,
      httpEnvSettingsFailureBudget = defaultFailureBudgetSettings
    }

-- | How long to wait between the attempts of one call.
data Backoff
  = -- | A random wait between none and the given base doubled once per
    -- attempt so far, so that callers that failed together do not retry
    -- together.
    BackoffFullJitter !NominalDiffTime
  deriving (Show, Eq, Generic)

instance Validity Backoff where
  validate = validateBackoff

-- Top-level so that the 'ListLit' mutation dropping 'genericValidate' can be
-- disabled precisely: a duration is always valid, so dropping it is equivalent.
validateBackoff :: Backoff -> Validation
validateBackoff backoff@(BackoffFullJitter base) =
  mconcat
    [ genericValidate backoff,
      declare "the base of the backoff is positive" $ base > 0
    ]
{-# ANN validateBackoff ("DisableMutation: ListLit" :: String) #-}

-- | The retry policy that waits as the backoff says, with no limit of its own.
backoffPolicy :: (MonadIO m) => Backoff -> RetryPolicyM m
backoffPolicy = \case
  BackoffFullJitter base -> fullJitterBackoff (round (base * 1_000_000))

-- | What an operator set of an 'HttpEnvSettings', field by field.
--
-- 'Nothing' leaves the field as whatever it would otherwise be.
data HttpEnvOverrides = HttpEnvOverrides
  { httpEnvOverridesAttemptsPerRequest :: !(Maybe Attempts),
    httpEnvOverridesBackoffBase :: !(Maybe NominalDiffTime),
    httpEnvOverridesFailureThreshold :: !(Maybe Word),
    httpEnvOverridesResetTimeout :: !(Maybe NominalDiffTime),
    httpEnvOverridesFailureBudgetFailures :: !(Maybe Word),
    httpEnvOverridesFailureBudgetWindow :: !(Maybe NominalDiffTime)
  }
  deriving (Show, Eq, Generic)

instance Validity HttpEnvOverrides where
  validate = validateHttpEnvOverrides

-- Top-level so that the 'ListLit' mutation dropping 'genericValidate' can be
-- disabled precisely: it checks only the attempts, which the declaration of
-- 'Attempts's own validity checks too.
--
-- Matched positionally on purpose, as in 'applyHttpEnvOverrides'.
validateHttpEnvOverrides :: HttpEnvOverrides -> Validation
validateHttpEnvOverrides overrides@(HttpEnvOverrides _ backoffBase threshold resetTimeout failures window) =
  mconcat
    [ genericValidate overrides,
      declare "a backoff base it sets is positive" $ all (> 0) backoffBase,
      declare "a failure threshold it sets is at least 1" $ all (>= 1) threshold,
      declare "a reset timeout it sets is positive" $ all (> 0) resetTimeout,
      declare "a failure budget it sets allows at least one failure" $ all (>= 1) failures,
      declare "a failure budget window it sets is positive" $ all (> 0) window
    ]
{-# ANN validateHttpEnvOverrides ("DisableMutation: ListLit" :: String) #-}

-- | Overrides that override nothing.
noHttpEnvOverrides :: HttpEnvOverrides
noHttpEnvOverrides =
  HttpEnvOverrides
    { httpEnvOverridesAttemptsPerRequest = Nothing,
      httpEnvOverridesBackoffBase = Nothing,
      httpEnvOverridesFailureThreshold = Nothing,
      httpEnvOverridesResetTimeout = Nothing,
      httpEnvOverridesFailureBudgetFailures = Nothing,
      httpEnvOverridesFailureBudgetWindow = Nothing
    }

-- | Set every field the overrides set, and leave the others.
applyHttpEnvOverrides :: HttpEnvOverrides -> HttpEnvSettings -> HttpEnvSettings
-- Matched positionally on purpose: a record pattern would silently ignore a
-- field added later, where this fails to compile until it is applied here.
applyHttpEnvOverrides (HttpEnvOverrides attempts backoffBase threshold resetTimeout failures window) settings =
  let orElse :: Maybe a -> a -> a
      orElse = flip fromMaybe
      breaker = httpEnvSettingsCircuitBreaker settings
      budget = httpEnvSettingsFailureBudget settings
   in HttpEnvSettings
        { httpEnvSettingsAttemptsPerRequest =
            attempts `orElse` httpEnvSettingsAttemptsPerRequest settings,
          httpEnvSettingsBackoff =
            case httpEnvSettingsBackoff settings of
              BackoffFullJitter base ->
                BackoffFullJitter (backoffBase `orElse` base),
          httpEnvSettingsCircuitBreaker =
            CircuitBreakerSettings
              { circuitBreakerSettingsFailureThreshold =
                  threshold `orElse` circuitBreakerSettingsFailureThreshold breaker,
                circuitBreakerSettingsResetTimeout =
                  resetTimeout `orElse` circuitBreakerSettingsResetTimeout breaker
              },
          httpEnvSettingsFailureBudget =
            FailureBudgetSettings
              { failureBudgetSettingsFailures =
                  failures `orElse` failureBudgetSettingsFailures budget,
                failureBudgetSettingsWindow =
                  window `orElse` failureBudgetSettingsWindow budget
              }
        }

-- | What one dependency is called with, field by field: its own block wins
-- over the global settings.
--
-- An application's own choice for a dependency belongs in the defaults of
-- that dependency's block ('httpEnvOverridesParser'), so that an operator's
-- block replaces it field by field and the global settings fill in the rest.
resolveHttpEnvSettings ::
  -- | The global settings, shared by every dependency.
  HttpEnvSettings ->
  -- | This dependency's own block.
  HttpEnvOverrides ->
  HttpEnvSettings
resolveHttpEnvSettings global own = applyHttpEnvOverrides own global

-- | Overrides that set every field to what the settings hold.
fullHttpEnvOverrides :: HttpEnvSettings -> HttpEnvOverrides
fullHttpEnvOverrides (HttpEnvSettings attempts backoff breaker budget) =
  HttpEnvOverrides
    { httpEnvOverridesAttemptsPerRequest = Just attempts,
      httpEnvOverridesBackoffBase = case backoff of
        BackoffFullJitter base -> Just base,
      httpEnvOverridesFailureThreshold = Just (circuitBreakerSettingsFailureThreshold breaker),
      httpEnvOverridesResetTimeout = Just (circuitBreakerSettingsResetTimeout breaker),
      httpEnvOverridesFailureBudgetFailures = Just (failureBudgetSettingsFailures budget),
      httpEnvOverridesFailureBudgetWindow = Just (failureBudgetSettingsWindow budget)
    }

-- | The global settings, every field defaulting to 'defaultHttpEnvSettings'.
instance HasParser HttpEnvSettings where
  settingsParser =
    (`applyHttpEnvOverrides` defaultHttpEnvSettings)
      <$> httpEnvOverridesParser (fullHttpEnvOverrides defaultHttpEnvSettings)

-- | A dependency's block, defaulting to the given overrides: the
-- application's own choice for that dependency.
--
-- A field the given overrides leave unset has no default here, and falls
-- back to the global settings ('resolveHttpEnvSettings').
--
-- Each field is checked after reading rather than in the reader, so that the
-- check holds for a configuration file too, which a reader is never given.
httpEnvOverridesParser :: HttpEnvOverrides -> Parser HttpEnvOverrides
httpEnvOverridesParser (HttpEnvOverrides attempts backoffBase threshold resetTimeout failures window) =
  let -- Optional without a default, or always set with one.
      field :: (Show a) => Maybe a -> (a -> Either HttpEnvOverridesError b) -> [Builder a] -> Parser (Maybe b)
      field mDefault validateField builders =
        let checked = checkMapEither (first renderHttpEnvOverridesError . validateField)
         in case mDefault of
              Nothing -> optional (checked (setting builders))
              Just d -> Just <$> checked (setting (builders ++ [value d]))
      durationField :: Maybe NominalDiffTime -> HttpEnvOverridesError -> String -> String -> Parser (Maybe NominalDiffTime)
      durationField mDefault err helpText key =
        fmap unDuration
          <$> field
            (Duration <$> mDefault)
            (\d -> if unDuration d > 0 then Right d else Left err)
            [ help helpText,
              reader $ eitherReader (first renderDurationParseError . parseDuration),
              name key,
              metavar "DURATION"
            ]
   in HttpEnvOverrides
        <$> field
          (unAttempts <$> attempts)
          (\n -> if n >= 1 then Right (Attempts n) else Left HttpEnvOverridesErrorNoAttempts)
          [ help "Requests per call, retries included",
            reader auto,
            name "attempts-per-request",
            metavar "COUNT"
          ]
        <*> durationField
          backoffBase
          HttpEnvOverridesErrorBackoffBaseNotPositive
          "Base delay of the backoff between attempts"
          "backoff-base"
        <*> field
          threshold
          (\n -> if n >= 1 then Right n else Left HttpEnvOverridesErrorNoFailureThreshold)
          [ help "Consecutive failed requests that open the circuit breaker",
            reader auto,
            name "circuit-breaker-failure-threshold",
            metavar "COUNT"
          ]
        <*> durationField
          resetTimeout
          HttpEnvOverridesErrorResetTimeoutNotPositive
          "How long the circuit breaker stays open before a probe"
          "circuit-breaker-reset-timeout"
        <*> field
          failures
          (\n -> if n >= 1 then Right n else Left HttpEnvOverridesErrorNoFailures)
          [ help "Failed requests within the window that report a dependency as unwell",
            reader auto,
            name "failure-budget-failures",
            metavar "COUNT"
          ]
        <*> durationField
          window
          HttpEnvOverridesErrorWindowNotPositive
          "How long a failed request counts towards the failure budget"
          "failure-budget-window"

-- | A value an operator gave that no dependency can be called with.
data HttpEnvOverridesError
  = HttpEnvOverridesErrorNoAttempts
  | HttpEnvOverridesErrorBackoffBaseNotPositive
  | HttpEnvOverridesErrorNoFailureThreshold
  | HttpEnvOverridesErrorResetTimeoutNotPositive
  | HttpEnvOverridesErrorNoFailures
  | HttpEnvOverridesErrorWindowNotPositive

renderHttpEnvOverridesError :: HttpEnvOverridesError -> String
renderHttpEnvOverridesError = \case
  HttpEnvOverridesErrorNoAttempts -> "a call must be allowed at least one request"
  HttpEnvOverridesErrorBackoffBaseNotPositive -> "the backoff base must be positive"
  HttpEnvOverridesErrorNoFailureThreshold -> "the circuit-breaker failure threshold must be at least 1"
  HttpEnvOverridesErrorResetTimeoutNotPositive -> "the circuit-breaker reset timeout must be positive"
  HttpEnvOverridesErrorNoFailures -> "the failure budget must allow at least one failure"
  HttpEnvOverridesErrorWindowNotPositive -> "the failure budget window must be positive"

-- | Build a live 'HttpEnv' from a name, settings, a log policy and a manager.
--
-- Each call constructs a /fresh/ circuit breaker (named for the dependency it
-- guards, see 'newCircuitBreaker') and a fresh failure budget, so separate
-- dependencies (separate 'newHttpEnv' calls) get isolated breakers and budgets
-- even when they share the same settings.
newHttpEnv :: (MonadLoggerIO m) => Text -> HttpEnvSettings -> LogPolicy -> Manager -> m HttpEnv
newHttpEnv envName settings logPolicy manager = do
  breaker <- newCircuitBreaker envName (httpEnvSettingsCircuitBreaker settings)
  budget <- newFailureBudget (httpEnvSettingsFailureBudget settings)
  pure
    HttpEnv
      { httpEnvManager = manager,
        httpEnvRetryPolicy =
          HttpRetryPolicy
            ( backoffPolicy (httpEnvSettingsBackoff settings)
                <> limitAttempts (httpEnvSettingsAttemptsPerRequest settings)
            ),
        httpEnvCircuitBreaker = Just breaker,
        httpEnvFailureBudget = Just budget,
        httpEnvTokenLimiter = Nothing,
        httpEnvLogPolicy = logPolicy
      }
