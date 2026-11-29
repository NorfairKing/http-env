{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

-- | Configuration for 'Network.HTTP.Env.HttpClient.HttpEnv'.
-- Overrides are applied after parsing, because opt-env-conf cannot use one
-- parsed value as another's default.
module Network.HTTP.Env.OptParse
  ( HttpEnvSettings (..),
    defaultHttpEnvSettings,
    BackoffSettings (..),
    defaultBackoffSettings,
    backoffPolicy,
    BackoffOverrides (..),
    HttpEnvOverrides (..),
    CircuitBreakerOverrides (..),
    FailureBudgetOverrides (..),
    noHttpEnvOverrides,
    applyHttpEnvOverrides,
    resolveHttpEnvSettings,
    httpEnvOverridesParser,
    fullHttpEnvOverrides,
    HttpEnvName (..),
    newHttpEnv,
  )
where

import Autodocodec (bimapCodec, codec)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Logger.CallStack (MonadLoggerIO)
import Control.Retry (RetryPolicyM, capDelay, fullJitterBackoff, limitRetriesByCumulativeDelay)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Data.Validity
import Data.Validity.Time ()
import GHC.Generics (Generic)
import Network.HTTP.Client (Manager)
import Network.HTTP.Env.CircuitBreaker
import Network.HTTP.Env.CircuitBreaker.Retry (Attempts (..), defaultAttempts, limitAttempts)
import Network.HTTP.Env.FailureBudget
import Network.HTTP.Env.HttpClient (HttpEnv (..))
import Network.HTTP.Env.LogPolicy (LogPolicy)
import Network.HTTP.Env.Numeric (integerToCount, nominalDiffTimeToMicros)
import Network.HTTP.Env.OptParse.Duration (Duration (..), parseDuration, renderDurationParseError)
import Network.HTTP.Env.RateLimit (RateLimitHeaders, parseRateLimitHeaders, renderRateLimitHeaders)
import OptEnvConf
import Text.Read (readMaybe)

-- | Everything about how one dependency is called that an operator may tune.
data HttpEnvSettings = HttpEnvSettings
  { -- | How many requests one call may make, retries included.
    httpEnvSettingsAttemptsPerRequest :: !Attempts,
    -- | How long to wait between the attempts of one call.
    httpEnvSettingsBackoff :: !BackoffSettings,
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
-- * 4 attempts per request, with 'defaultBackoffSettings' between them;
-- * a circuit breaker that opens after 5 consecutive failed requests and
--   probes after 30s;
-- * a failure budget of 10 failed requests an hour;
-- * no rate-limit headers.
defaultHttpEnvSettings :: HttpEnvSettings
defaultHttpEnvSettings =
  HttpEnvSettings
    { httpEnvSettingsAttemptsPerRequest = defaultAttempts,
      httpEnvSettingsBackoff = defaultBackoffSettings,
      httpEnvSettingsCircuitBreaker = defaultCircuitBreakerSettings,
      httpEnvSettingsFailureBudget = defaultFailureBudgetSettings,
      httpEnvSettingsRateLimitHeaders = Nothing
    }

-- | How long to wait between the attempts of one call.
data BackoffSettings = BackoffSettings
  { -- | A full-jitter wait: a random time between half and all of the base
    -- doubled once per attempt so far.
    backoffSettingsBase :: !NominalDiffTime,
    -- | The longest any one wait may be.
    backoffSettingsMaxDelay :: !NominalDiffTime,
    -- | The most one call may wait in all; no attempt is made past it.
    backoffSettingsMaxTotalDelay :: !NominalDiffTime
  }
  deriving (Show, Eq, Generic)

instance Validity BackoffSettings where
  validate = validateBackoffSettings

-- Equivalent: genericValidate of durations is always valid.
validateBackoffSettings :: BackoffSettings -> Validation
validateBackoffSettings backoff@(BackoffSettings base maxDelay maxTotalDelay) =
  mconcat
    [ genericValidate backoff,
      declare "the base of the backoff is positive" $ base > 0,
      declare "the longest wait is positive" $ maxDelay > 0,
      declare "the longest total wait is positive" $ maxTotalDelay > 0
    ]
{-# ANN validateBackoffSettings ("DisableMutation: ListLit" :: String) #-}

-- | Waits based on 1s, none longer than 30s and no more than 60s in all.
defaultBackoffSettings :: BackoffSettings
defaultBackoffSettings =
  BackoffSettings
    { backoffSettingsBase = 1,
      backoffSettingsMaxDelay = 30,
      backoffSettingsMaxTotalDelay = 60
    }

-- | The retry policy that waits as the backoff says, with no limit on
-- attempts of its own.
backoffPolicy :: (MonadIO m) => BackoffSettings -> RetryPolicyM m
backoffPolicy (BackoffSettings base maxDelay maxTotalDelay) =
  limitRetriesByCumulativeDelay
    (nominalDiffTimeToMicros maxTotalDelay)
    (capDelay (nominalDiffTimeToMicros maxDelay) (fullJitterBackoff (nominalDiffTimeToMicros base)))

-- | What an operator set of a t'HttpEnvSettings'; 'Nothing' leaves a field be.
data HttpEnvOverrides = HttpEnvOverrides
  { -- | @attempts-per-request@
    httpEnvOverridesAttemptsPerRequest :: !(Maybe Attempts),
    -- | @backoff.*@
    httpEnvOverridesBackoff :: !BackoffOverrides,
    -- | @circuit-breaker.*@
    httpEnvOverridesCircuitBreaker :: !CircuitBreakerOverrides,
    -- | @failure-budget.*@
    httpEnvOverridesFailureBudget :: !FailureBudgetOverrides,
    -- | @rate-limit-headers@; @Just Nothing@ turns it off.
    httpEnvOverridesRateLimitHeaders :: !(Maybe (Maybe RateLimitHeaders))
  }
  deriving (Show, Eq, Generic)

instance Validity HttpEnvOverrides

-- | What an operator set of a t'BackoffSettings'.
data BackoffOverrides = BackoffOverrides
  { -- | @base@
    backoffOverridesBase :: !(Maybe NominalDiffTime),
    -- | @max-delay@
    backoffOverridesMaxDelay :: !(Maybe NominalDiffTime),
    -- | @max-total-delay@
    backoffOverridesMaxTotalDelay :: !(Maybe NominalDiffTime)
  }
  deriving (Show, Eq, Generic)

instance Validity BackoffOverrides where
  validate = validateBackoffOverrides

-- Equivalent: genericValidate of durations is always valid.
validateBackoffOverrides :: BackoffOverrides -> Validation
validateBackoffOverrides overrides@(BackoffOverrides base maxDelay maxTotalDelay) =
  mconcat
    [ genericValidate overrides,
      declare "a backoff base it sets is positive" $ all (> 0) base,
      declare "a longest wait it sets is positive" $ all (> 0) maxDelay,
      declare "a longest total wait it sets is positive" $ all (> 0) maxTotalDelay
    ]
{-# ANN validateBackoffOverrides ("DisableMutation: ListLit" :: String) #-}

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
      httpEnvOverridesBackoff =
        BackoffOverrides
          { backoffOverridesBase = Nothing,
            backoffOverridesMaxDelay = Nothing,
            backoffOverridesMaxTotalDelay = Nothing
          },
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
      (BackoffOverrides base maxDelay maxTotalDelay)
      (CircuitBreakerOverrides threshold resetTimeout)
      (FailureBudgetOverrides failures window)
      rateLimitHeaders
    )
  settings =
    let orElse :: Maybe a -> a -> a
        orElse = flip fromMaybe
        backoff = httpEnvSettingsBackoff settings
        breaker = httpEnvSettingsCircuitBreaker settings
        budget = httpEnvSettingsFailureBudget settings
     in HttpEnvSettings
          { httpEnvSettingsAttemptsPerRequest =
              attempts `orElse` httpEnvSettingsAttemptsPerRequest settings,
            httpEnvSettingsBackoff =
              BackoffSettings
                { backoffSettingsBase = base `orElse` backoffSettingsBase backoff,
                  backoffSettingsMaxDelay = maxDelay `orElse` backoffSettingsMaxDelay backoff,
                  backoffSettingsMaxTotalDelay = maxTotalDelay `orElse` backoffSettingsMaxTotalDelay backoff
                },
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
      httpEnvOverridesBackoff =
        BackoffOverrides
          { backoffOverridesBase = Just (backoffSettingsBase backoff),
            backoffOverridesMaxDelay = Just (backoffSettingsMaxDelay backoff),
            backoffOverridesMaxTotalDelay = Just (backoffSettingsMaxTotalDelay backoff)
          },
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
      (BackoffOverrides base maxDelay maxTotalDelay)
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
              reader countReader,
              name "attempts-per-request",
              metavar "COUNT"
            ]
          <*> subAll
            "backoff"
            ( BackoffOverrides
                <$> durationField
                  base
                  HttpEnvOverridesErrorBackoffBaseNotPositive
                  "Base of the random wait between attempts, doubled once per attempt"
                  "base"
                <*> durationField
                  maxDelay
                  HttpEnvOverridesErrorBackoffMaxDelayNotPositive
                  "Longest wait between two attempts"
                  "max-delay"
                <*> durationField
                  maxTotalDelay
                  HttpEnvOverridesErrorBackoffMaxTotalDelayNotPositive
                  "Most one call waits between its attempts in all"
                  "max-total-delay"
            )
          <*> subAll
            "circuit-breaker"
            ( CircuitBreakerOverrides
                <$> field
                  threshold
                  (\n -> if n >= 1 then Right n else Left HttpEnvOverridesErrorNoFailureThreshold)
                  [ help "Consecutive failed requests that open the circuit breaker",
                    reader countReader,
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
                    reader countReader,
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

-- | A whole number that fits in an 'Int'.
countReader :: Reader Word
countReader = eitherReader $ \s ->
  case readMaybe s >>= integerToCount of
    Just n -> Right n
    Nothing -> Left (unwords ["not a count:", show s])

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
  | HttpEnvOverridesErrorBackoffMaxDelayNotPositive
  | HttpEnvOverridesErrorBackoffMaxTotalDelayNotPositive
  | HttpEnvOverridesErrorNoFailureThreshold
  | HttpEnvOverridesErrorResetTimeoutNotPositive
  | HttpEnvOverridesErrorNoFailures
  | HttpEnvOverridesErrorWindowNotPositive
  | HttpEnvOverridesErrorUnknownRateLimitHeaders !String

renderHttpEnvOverridesError :: HttpEnvOverridesError -> String
renderHttpEnvOverridesError = \case
  HttpEnvOverridesErrorNoAttempts -> "a call must be allowed at least one request"
  HttpEnvOverridesErrorBackoffBaseNotPositive -> "the backoff base must be positive"
  HttpEnvOverridesErrorBackoffMaxDelayNotPositive -> "the longest wait must be positive"
  HttpEnvOverridesErrorBackoffMaxTotalDelayNotPositive -> "the longest total wait must be positive"
  HttpEnvOverridesErrorNoFailureThreshold -> "the circuit-breaker failure threshold must be at least 1"
  HttpEnvOverridesErrorResetTimeoutNotPositive -> "the circuit-breaker reset timeout must be positive"
  HttpEnvOverridesErrorNoFailures -> "the failure budget must allow at least one failure"
  HttpEnvOverridesErrorWindowNotPositive -> "the failure budget window must be positive"
  HttpEnvOverridesErrorUnknownRateLimitHeaders s -> unwords ["unknown rate-limit headers:", show s]

-- | Which dependency an env is for, as its breaker's log lines name it.
newtype HttpEnvName = HttpEnvName {unHttpEnvName :: Text}

-- | A live t'HttpEnv' with a fresh circuit breaker and failure budget.
newHttpEnv :: (MonadLoggerIO m) => HttpEnvName -> HttpEnvSettings -> LogPolicy -> Manager -> m HttpEnv
newHttpEnv envName settings logPolicy manager = do
  breaker <- newCircuitBreaker (unHttpEnvName envName) (httpEnvSettingsCircuitBreaker settings)
  budget <- newFailureBudget (httpEnvSettingsFailureBudget settings)
  pure
    HttpEnv
      { httpEnvManager = manager,
        httpEnvRetryPolicy =
          backoffPolicy (httpEnvSettingsBackoff settings)
            <> limitAttempts (httpEnvSettingsAttemptsPerRequest settings),
        httpEnvCircuitBreaker = Just breaker,
        httpEnvFailureBudget = Just budget,
        httpEnvRequestLimiter = Nothing,
        httpEnvLogPolicy = logPolicy,
        httpEnvRateLimitHeaders = httpEnvSettingsRateLimitHeaders settings
      }
