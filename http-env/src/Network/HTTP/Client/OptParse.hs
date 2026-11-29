{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}

-- | Configuration for 'Network.HTTP.Client.Env.HttpEnv'.
-- Overrides are applied after parsing, because opt-env-conf cannot use one
-- parsed value as another's default.
module Network.HTTP.Client.OptParse
  ( HttpEnvSettings (..),
    defaultHttpEnvSettings,
    Backoff (..),
    backoffPolicy,
    HttpEnvOverrides (..),
    CircuitBreakerOverrides (..),
    FailureBudgetOverrides (..),
    noHttpEnvOverrides,
    applyHttpEnvOverrides,
    resolveHttpEnvSettings,
    httpEnvOverridesParser,
    fullHttpEnvOverrides,
    newHttpEnv,
  )
where

import Autodocodec (bimapCodec, codec)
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
import Network.HTTP.Client.RateLimit (RateLimitHeaders, parseRateLimitHeaders, renderRateLimitHeaders)
import OptEnvConf

-- | Everything about how one dependency is called that an operator may tune.
data HttpEnvSettings = HttpEnvSettings
  { -- | How many requests one call may make, retries included.
    httpEnvSettingsAttemptsPerRequest :: !Attempts,
    -- | How long to wait between the attempts of one call.
    httpEnvSettingsBackoff :: !Backoff,
    -- | When to stop sending requests.
    httpEnvSettingsCircuitBreaker :: !CircuitBreakerSettings,
    -- | When to report the dependency as unwell.
    httpEnvSettingsFailureBudget :: !FailureBudgetSettings,
    -- | Off unless chosen, because which headers a dependency sends is its own.
    httpEnvSettingsRateLimitHeaders :: !(Maybe RateLimitHeaders)
  }
  deriving (Show, Eq, Generic)

instance Validity HttpEnvSettings

-- | What a dependency is called with when the application chooses nothing:
--
-- * 4 attempts per request, waiting a full-jitter backoff based on 1s between them;
-- * a circuit breaker that opens after 5 consecutive failed requests and
--   probes after 30s;
-- * a failure budget of 5 failed requests an hour;
-- * no rate-limit headers.
defaultHttpEnvSettings :: HttpEnvSettings
defaultHttpEnvSettings =
  HttpEnvSettings
    { httpEnvSettingsAttemptsPerRequest = defaultAttempts,
      httpEnvSettingsBackoff = BackoffFullJitter 1,
      httpEnvSettingsCircuitBreaker = defaultCircuitBreakerSettings,
      httpEnvSettingsFailureBudget = defaultFailureBudgetSettings,
      httpEnvSettingsRateLimitHeaders = Nothing
    }

-- | How long to wait between the attempts of one call.
data Backoff
  = -- | A random wait up to the base doubled once per attempt so far.
    BackoffFullJitter !NominalDiffTime
  deriving (Show, Eq, Generic)

instance Validity Backoff where
  validate = validateBackoff

-- Equivalent: genericValidate of a duration is always valid.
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

-- | What an operator set of a t'HttpEnvSettings'; 'Nothing' leaves a field be.
data HttpEnvOverrides = HttpEnvOverrides
  { -- | @attempts-per-request@
    httpEnvOverridesAttemptsPerRequest :: !(Maybe Attempts),
    -- | @backoff.base@
    httpEnvOverridesBackoffBase :: !(Maybe NominalDiffTime),
    -- | @circuit-breaker.*@
    httpEnvOverridesCircuitBreaker :: !CircuitBreakerOverrides,
    -- | @failure-budget.*@
    httpEnvOverridesFailureBudget :: !FailureBudgetOverrides,
    -- | @rate-limit-headers@; @Just Nothing@ turns it off.
    httpEnvOverridesRateLimitHeaders :: !(Maybe (Maybe RateLimitHeaders))
  }
  deriving (Show, Eq, Generic)

instance Validity HttpEnvOverrides where
  validate = validateHttpEnvOverrides

-- Equivalent: genericValidate checks only what this checks too.
-- Matched positionally so that a new field fails to compile here.
validateHttpEnvOverrides :: HttpEnvOverrides -> Validation
validateHttpEnvOverrides overrides@(HttpEnvOverrides _ backoffBase _ _ _) =
  mconcat
    [ genericValidate overrides,
      declare "a backoff base it sets is positive" $ all (> 0) backoffBase
    ]
{-# ANN validateHttpEnvOverrides ("DisableMutation: ListLit" :: String) #-}

-- | What an operator set of a t'CircuitBreakerSettings'.
data CircuitBreakerOverrides = CircuitBreakerOverrides
  { -- | @failure-threshold@
    circuitBreakerOverridesFailureThreshold :: !(Maybe Word),
    -- | @reset-timeout@
    circuitBreakerOverridesResetTimeout :: !(Maybe NominalDiffTime)
  }
  deriving (Show, Eq, Generic)

instance Validity CircuitBreakerOverrides where
  validate = validateCircuitBreakerOverrides

-- Equivalent: genericValidate of a count and a duration is always valid.
validateCircuitBreakerOverrides :: CircuitBreakerOverrides -> Validation
validateCircuitBreakerOverrides overrides@(CircuitBreakerOverrides threshold resetTimeout) =
  mconcat
    [ genericValidate overrides,
      declare "a failure threshold it sets is at least 1" $ all (>= 1) threshold,
      declare "a reset timeout it sets is positive" $ all (> 0) resetTimeout
    ]
{-# ANN validateCircuitBreakerOverrides ("DisableMutation: ListLit" :: String) #-}

-- | What an operator set of a t'FailureBudgetSettings'.
data FailureBudgetOverrides = FailureBudgetOverrides
  { -- | @failures@
    failureBudgetOverridesFailures :: !(Maybe Word),
    -- | @window@
    failureBudgetOverridesWindow :: !(Maybe NominalDiffTime)
  }
  deriving (Show, Eq, Generic)

instance Validity FailureBudgetOverrides where
  validate = validateFailureBudgetOverrides

-- Equivalent: genericValidate of a count and a duration is always valid.
validateFailureBudgetOverrides :: FailureBudgetOverrides -> Validation
validateFailureBudgetOverrides overrides@(FailureBudgetOverrides failures window) =
  mconcat
    [ genericValidate overrides,
      declare "a failure budget it sets allows at least one failure" $ all (>= 1) failures,
      declare "a failure budget window it sets is positive" $ all (> 0) window
    ]
{-# ANN validateFailureBudgetOverrides ("DisableMutation: ListLit" :: String) #-}

-- | Overrides that override nothing.
noHttpEnvOverrides :: HttpEnvOverrides
noHttpEnvOverrides =
  HttpEnvOverrides
    { httpEnvOverridesAttemptsPerRequest = Nothing,
      httpEnvOverridesBackoffBase = Nothing,
      httpEnvOverridesCircuitBreaker =
        CircuitBreakerOverrides
          { circuitBreakerOverridesFailureThreshold = Nothing,
            circuitBreakerOverridesResetTimeout = Nothing
          },
      httpEnvOverridesFailureBudget =
        FailureBudgetOverrides
          { failureBudgetOverridesFailures = Nothing,
            failureBudgetOverridesWindow = Nothing
          },
      httpEnvOverridesRateLimitHeaders = Nothing
    }

-- | Set every field the overrides set, and leave the others.
applyHttpEnvOverrides :: HttpEnvOverrides -> HttpEnvSettings -> HttpEnvSettings
-- Matched positionally so that a new field fails to compile here.
applyHttpEnvOverrides
  ( HttpEnvOverrides
      attempts
      backoffBase
      (CircuitBreakerOverrides threshold resetTimeout)
      (FailureBudgetOverrides failures window)
      rateLimitHeaders
    )
  settings =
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
                },
            httpEnvSettingsRateLimitHeaders =
              rateLimitHeaders `orElse` httpEnvSettingsRateLimitHeaders settings
          }

-- | What one dependency is called with: its own block wins over the global one.
resolveHttpEnvSettings ::
  HttpEnvSettings ->
  HttpEnvOverrides ->
  HttpEnvSettings
resolveHttpEnvSettings global own = applyHttpEnvOverrides own global

-- | Overrides that set every field to what the settings hold.
fullHttpEnvOverrides :: HttpEnvSettings -> HttpEnvOverrides
fullHttpEnvOverrides (HttpEnvSettings attempts backoff breaker budget rateLimitHeaders) =
  HttpEnvOverrides
    { httpEnvOverridesAttemptsPerRequest = Just attempts,
      httpEnvOverridesBackoffBase = case backoff of
        BackoffFullJitter base -> Just base,
      httpEnvOverridesCircuitBreaker =
        CircuitBreakerOverrides
          { circuitBreakerOverridesFailureThreshold = Just (circuitBreakerSettingsFailureThreshold breaker),
            circuitBreakerOverridesResetTimeout = Just (circuitBreakerSettingsResetTimeout breaker)
          },
      httpEnvOverridesFailureBudget =
        FailureBudgetOverrides
          { failureBudgetOverridesFailures = Just (failureBudgetSettingsFailures budget),
            failureBudgetOverridesWindow = Just (failureBudgetSettingsWindow budget)
          },
      httpEnvOverridesRateLimitHeaders = Just rateLimitHeaders
    }

-- | The global settings, every field defaulting to 'defaultHttpEnvSettings'.
instance HasParser HttpEnvSettings where
  settingsParser =
    (`applyHttpEnvOverrides` defaultHttpEnvSettings)
      <$> httpEnvOverridesParser (fullHttpEnvOverrides defaultHttpEnvSettings)

-- | A dependency's block, defaulting to the application's choice for it.
httpEnvOverridesParser :: HttpEnvOverrides -> Parser HttpEnvOverrides
httpEnvOverridesParser
  ( HttpEnvOverrides
      attempts
      backoffBase
      (CircuitBreakerOverrides threshold resetTimeout)
      (FailureBudgetOverrides failures window)
      rateLimitHeaders
    ) =
    -- Checked after reading rather than in the reader, so that the check also
    -- holds for a configuration file, which a reader is never given.
    let field :: (Show a) => Maybe a -> (a -> Either HttpEnvOverridesError b) -> [Builder a] -> Parser (Maybe b)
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
          <*> subAll
            "backoff"
            ( durationField
                backoffBase
                HttpEnvOverridesErrorBackoffBaseNotPositive
                "Base delay of the backoff between attempts"
                "base"
            )
          <*> subAll
            "circuit-breaker"
            ( CircuitBreakerOverrides
                <$> field
                  threshold
                  (\n -> if n >= 1 then Right n else Left HttpEnvOverridesErrorNoFailureThreshold)
                  [ help "Consecutive failed requests that open the circuit breaker",
                    reader auto,
                    name "failure-threshold",
                    metavar "COUNT"
                  ]
                <*> durationField
                  resetTimeout
                  HttpEnvOverridesErrorResetTimeoutNotPositive
                  "How long the circuit breaker stays open before a probe"
                  "reset-timeout"
            )
          <*> subAll
            "failure-budget"
            ( FailureBudgetOverrides
                <$> field
                  failures
                  (\n -> if n >= 1 then Right n else Left HttpEnvOverridesErrorNoFailures)
                  [ help "Failed requests within the window that report a dependency as unwell",
                    reader auto,
                    name "failures",
                    metavar "COUNT"
                  ]
                <*> durationField
                  window
                  HttpEnvOverridesErrorWindowNotPositive
                  "How long a failed request counts towards the failure budget"
                  "window"
            )
          <*> rateLimitHeadersField rateLimitHeaders

-- | @rate-limit-headers@: @none@ or one of 'renderRateLimitHeaders'.
rateLimitHeadersField :: Maybe (Maybe RateLimitHeaders) -> Parser (Maybe (Maybe RateLimitHeaders))
rateLimitHeadersField mDefault =
  let parseChoice :: String -> Either HttpEnvOverridesError (Maybe RateLimitHeaders)
      parseChoice s =
        maybe (Left (HttpEnvOverridesErrorUnknownRateLimitHeaders s)) Right (parseRateLimitHeadersChoice s)
      builders :: [Builder (Maybe RateLimitHeaders)]
      builders =
        [ help "Headers the dependency reports a spent quota in: none, x-ratelimit, ratelimit-reset or ratelimit",
          reader (eitherReader (first renderHttpEnvOverridesError . parseChoice)),
          option,
          long "rate-limit-headers",
          env "RATE_LIMIT_HEADERS",
          confWith "rate-limit-headers" (bimapCodec (first renderHttpEnvOverridesError . parseChoice) renderRateLimitHeadersChoice codec),
          metavar "HEADERS"
        ]
   in case mDefault of
        Nothing -> optional (setting builders)
        Just d -> Just <$> setting (builders ++ [valueWithShown renderRateLimitHeadersChoice d])

parseRateLimitHeadersChoice :: String -> Maybe (Maybe RateLimitHeaders)
parseRateLimitHeadersChoice = \case
  "none" -> Just Nothing
  s -> Just <$> parseRateLimitHeaders s

renderRateLimitHeadersChoice :: Maybe RateLimitHeaders -> String
renderRateLimitHeadersChoice = maybe "none" renderRateLimitHeaders

-- | A value an operator gave that no dependency can be called with.
data HttpEnvOverridesError
  = HttpEnvOverridesErrorNoAttempts
  | HttpEnvOverridesErrorBackoffBaseNotPositive
  | HttpEnvOverridesErrorNoFailureThreshold
  | HttpEnvOverridesErrorResetTimeoutNotPositive
  | HttpEnvOverridesErrorNoFailures
  | HttpEnvOverridesErrorWindowNotPositive
  | HttpEnvOverridesErrorUnknownRateLimitHeaders !String

renderHttpEnvOverridesError :: HttpEnvOverridesError -> String
renderHttpEnvOverridesError = \case
  HttpEnvOverridesErrorNoAttempts -> "a call must be allowed at least one request"
  HttpEnvOverridesErrorBackoffBaseNotPositive -> "the backoff base must be positive"
  HttpEnvOverridesErrorNoFailureThreshold -> "the circuit-breaker failure threshold must be at least 1"
  HttpEnvOverridesErrorResetTimeoutNotPositive -> "the circuit-breaker reset timeout must be positive"
  HttpEnvOverridesErrorNoFailures -> "the failure budget must allow at least one failure"
  HttpEnvOverridesErrorWindowNotPositive -> "the failure budget window must be positive"
  HttpEnvOverridesErrorUnknownRateLimitHeaders s -> unwords ["unknown rate-limit headers:", show s]

-- | A live t'HttpEnv' with a fresh circuit breaker and failure budget.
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
        httpEnvLogPolicy = logPolicy,
        httpEnvRateLimitHeaders = httpEnvSettingsRateLimitHeaders settings
      }
