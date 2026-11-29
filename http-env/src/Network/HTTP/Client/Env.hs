{-# LANGUAGE RankNTypes #-}

-- | A bundle of cross-cutting concerns for outgoing HTTP calls.
--
-- An 'HttpEnv' carries the HTTP manager, a retry policy, a log policy, and
-- two optional layers, so that every HTTP call can be made the same way and
-- gain (or skip) each layer uniformly:
--
--   * a retry policy ('httpEnvRetryPolicy'); a single attempt is just
--     'limitRetries' 0, though an env built by
--     'Network.HTTP.Client.OptParse.newHttpEnv' takes its request limit from
--     the breaker's threshold rather than from its caller,
--   * an optional circuit breaker ('httpEnvCircuitBreaker'),
--   * an optional failure budget ('httpEnvFailureBudget'), and
--   * an optional rate limiter ('httpEnvTokenLimiter').
--
-- The log policy ('httpEnvLogPolicy') decides what of each request and
-- response may reach a log.
--
-- 'httpCall' composes them: the token limiter gates the call, the retry policy
-- absorbs transient blips, and the circuit breaker, which each attempt within
-- that retry policy goes through, trips on a sustained outage so later calls
-- fail fast instead of hammering a dead dependency. Every faulty attempt is
-- also recorded against the failure budget, which only reports. The optional
-- layers are skipped when absent.
module Network.HTTP.Client.Env
  ( HttpEnv (..),
    HttpRetryPolicy (..),
    httpEnvResetTimeout,
    httpCall,
    HttpEnvReport (..),
    peekHttpEnv,
  )
where

import Control.CircuitBreaker
import Control.Concurrent.TokenLimiter.Concurrent (TokenLimiter, waitDebit)
import Control.FailureBudget (FailureBudgetEnv, FailureBudgetReport, peekFailureBudget)
import Control.Monad (forM_)
import Control.Monad.IO.Class
import Control.Monad.Logger.CallStack
import Control.Retry (RetryPolicyM)
import qualified Data.ByteString.Lazy as LB
import Data.Time (NominalDiffTime)
import Network.HTTP.Client (HttpException, Manager, Request, Response)
import Network.HTTP.Client.LogPolicy (LogPolicy)
import Network.HTTP.Client.Retry (httpLbsWithRetry)
import UnliftIO

-- | A retry policy usable in any 'MonadIO'. Wrapped in a newtype so it can
-- live in the 'HttpEnv' record (a bare @forall@ field would need
-- @ImpredicativeTypes@), and so it stays polymorphic in the caller's monad
-- (which keeps the ambient 'MonadLogger' that 'httpLbsWithRetry' logs through).
newtype HttpRetryPolicy = HttpRetryPolicy (forall m. (MonadIO m) => RetryPolicyM m)

-- | The manager and the layers that every HTTP call goes through.
data HttpEnv = HttpEnv
  { httpEnvManager :: !Manager,
    httpEnvRetryPolicy :: !HttpRetryPolicy,
    httpEnvCircuitBreaker :: !(Maybe CircuitBreakerEnv),
    httpEnvFailureBudget :: !(Maybe FailureBudgetEnv),
    httpEnvTokenLimiter :: !(Maybe TokenLimiter),
    httpEnvLogPolicy :: !LogPolicy
  }

-- | The reset timeout (cooldown) of this env's circuit breaker, or the default
-- reset timeout when the env carries no breaker (in which case the breaker can
-- never open, so the value is only a total-function placeholder). Used to
-- schedule a retry of a breaker-rejected call no sooner than the breaker could
-- have closed.
httpEnvResetTimeout :: HttpEnv -> NominalDiffTime
httpEnvResetTimeout =
  maybe
    (circuitBreakerSettingsResetTimeout defaultCircuitBreakerSettings)
    circuitBreakerResetTimeout
    . httpEnvCircuitBreaker

-- | Perform an HTTP request through the env's layers and read the whole
-- response body.
--
-- The error channel is a 'CircuitBreakerError':
-- @'Left' 'CircuitBreakerErrorOpen'@ when the breaker is open (the request is
-- not attempted at all), or @'Left' ('CircuitBreakerErrorUnderlying'
-- httpException)@ for a real failure. That way callers can tell the two apart
-- and, for instance, log a fast-fail at a lower level. A connection-level
-- failure or a 5xx (anything 'shouldRetryHttpRequest' would retry) counts as a
-- breaker failure; a 4xx counts as a success, because the dependency is up and
-- merely said no.
--
-- The token limiter is debited once per logical call, before the retry loop:
-- the breaker counts requests, but a quota we pace ourselves against is spent
-- by callers, and a caller asks once however many attempts its answer took.
httpCall ::
  (MonadLogger m, MonadUnliftIO m) =>
  HttpEnv ->
  Request ->
  m (Either (CircuitBreakerError HttpException) (Response LB.ByteString))
httpCall env request = do
  forM_ (httpEnvTokenLimiter env) $ \limiter -> liftIO $ waitDebit limiter 1
  let policy = case httpEnvRetryPolicy env of HttpRetryPolicy p -> p
  httpLbsWithRetry (httpEnvLogPolicy env) (httpEnvCircuitBreaker env) (httpEnvFailureBudget env) policy request (httpEnvManager env)

-- | What an env has to say about its dependency: what its breaker is doing
-- and how much of its failure budget is spent.
--
-- The two are reported side by side and not merged into one verdict, because
-- they answer different questions; how to combine them is up to whatever
-- tells a person or a dashboard.
-- Each is 'Nothing' for an env without one.
-- It names no dependency: whoever reports it knows which one they asked.
data HttpEnvReport = HttpEnvReport
  { httpEnvReportCircuit :: !(Maybe CircuitReport),
    httpEnvReportFailureBudget :: !(Maybe FailureBudgetReport)
  }
  deriving (Show, Eq)

-- | What the env has to say about its dependency right now.
--
-- Neither half counts as a call (see 'peekCircuitBreaker').
peekHttpEnv :: (MonadIO m) => HttpEnv -> m HttpEnvReport
peekHttpEnv env = do
  circuit <- traverse peekCircuitBreaker (httpEnvCircuitBreaker env)
  budget <- traverse peekFailureBudget (httpEnvFailureBudget env)
  pure
    HttpEnvReport
      { httpEnvReportCircuit = circuit,
        httpEnvReportFailureBudget = budget
      }
