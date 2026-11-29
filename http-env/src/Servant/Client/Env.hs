{-# LANGUAGE RankNTypes #-}

-- | The servant analogue of 'Network.HTTP.Client.Env'.
--
-- A 'ClientEnv' bundles servant's own 'Servant.ClientEnv' (which carries the
-- manager and base URL) with the cross-cutting layers for a call: a retry
-- policy, an optional circuit breaker, an optional failure budget, and an
-- optional token (rate) limiter.
-- 'callClient' / 'callStreamingClient' run a servant request through them,
-- mirroring 'Network.HTTP.Client.Env.httpCall': the limiter gates the call, and
-- each attempt the retry policy makes goes through the breaker.
module Servant.Client.Env
  ( ClientEnv (..),
    ClientRetryPolicy (..),
    servantClientEnv,
    peekClientEnv,
    callClient,
    callStreamingClient,
  )
where

import Control.CircuitBreaker
import Control.Concurrent.TokenLimiter.Concurrent (TokenLimiter, waitDebit)
import Control.DeepSeq (NFData)
import Control.FailureBudget (FailureBudgetEnv, peekFailureBudget)
import Control.Monad (forM_)
import Control.Monad.IO.Class
import Control.Monad.Logger.CallStack
import Control.Retry (RetryPolicyM)
import Network.HTTP.Client.Env (HttpEnv (..), HttpEnvReport (..), HttpRetryPolicy (..))
import Network.HTTP.Client.LogPolicy (LogPolicy)
import qualified Servant.Client as Servant
import Servant.Client.Retry
  ( runClientMWithRetries,
    runStreamingClientMWithRetries,
  )
import qualified Servant.Client.Streaming as Streaming

-- | A retry policy usable in any 'MonadIO', wrapped in a newtype so it can live
-- in the 'ClientEnv' record (a bare @forall@ field would need
-- @ImpredicativeTypes@) and stay polymorphic in the caller's monad. Mirrors
-- 'Network.HTTP.Client.Env.HttpRetryPolicy'. A single attempt is just a
-- 'Control.Retry.limitRetries' 0 policy.
newtype ClientRetryPolicy = ClientRetryPolicy (forall m. (MonadIO m) => RetryPolicyM m)

-- | Servant's 'Servant.ClientEnv' plus the layers every call goes through.
data ClientEnv = ClientEnv
  { clientEnvBase :: !Servant.ClientEnv,
    clientEnvRetryPolicy :: !ClientRetryPolicy,
    clientEnvCircuitBreaker :: !(Maybe CircuitBreakerEnv),
    clientEnvFailureBudget :: !(Maybe FailureBudgetEnv),
    clientEnvTokenLimiter :: !(Maybe TokenLimiter),
    -- | The log level at which to report each client error (see
    -- 'runClientMWithRetries'). Default to @const 'LevelError'@ (every error is
    -- a fault); a cache pointed at an upstream maps an upstream behaving like a
    -- cache (e.g. a 404 miss) to 'LevelWarn', so such outcomes stay visible
    -- without generating error-level alerts.
    clientEnvErrorLogLevel :: !(Servant.ClientError -> LogLevel),
    -- | What of each request and response may reach a log.
    clientEnvLogPolicy :: !LogPolicy
  }

-- | A servant 'ClientEnv' for a base URL, that goes through the same
-- name, manager, retry policy, breaker, failure budget, token limiter and log
-- policy as the given
-- 'HttpEnv'.
--
-- So that the servant client and the plain HTTP calls to one dependency share
-- its breaker and its budget, and one opens for both.
servantClientEnv :: HttpEnv -> Servant.BaseUrl -> (Servant.ClientError -> LogLevel) -> ClientEnv
servantClientEnv httpEnv baseUrl errorLogLevel =
  let HttpRetryPolicy policy = httpEnvRetryPolicy httpEnv
   in ClientEnv
        { clientEnvBase = Servant.mkClientEnv (httpEnvManager httpEnv) baseUrl,
          clientEnvRetryPolicy = ClientRetryPolicy policy,
          clientEnvCircuitBreaker = httpEnvCircuitBreaker httpEnv,
          clientEnvFailureBudget = httpEnvFailureBudget httpEnv,
          clientEnvTokenLimiter = httpEnvTokenLimiter httpEnv,
          clientEnvErrorLogLevel = errorLogLevel,
          clientEnvLogPolicy = httpEnvLogPolicy httpEnv
        }

-- | Run a one-shot servant request through the env's layers. The error channel
-- is a 'CircuitBreakerError': @'Left' 'CircuitBreakerErrorOpen'@ when the
-- breaker is open (the request is not attempted at all), or
-- @'Left' ('CircuitBreakerErrorUnderlying' clientError)@ for a real failure, so
-- callers can tell a fast-fail apart from a real failure.
callClient ::
  (MonadIO m, MonadLogger m) =>
  ClientEnv ->
  Servant.ClientM a ->
  m (Either (CircuitBreakerError Servant.ClientError) a)
callClient env func = do
  forM_ (clientEnvTokenLimiter env) $ \limiter -> liftIO (waitDebit limiter 1)
  let ClientRetryPolicy policy = clientEnvRetryPolicy env
  runClientMWithRetries (clientEnvLogPolicy env) (clientEnvCircuitBreaker env) (clientEnvFailureBudget env) (clientEnvErrorLogLevel env) policy func (clientEnvBase env)

-- | Streaming counterpart of 'callClient'.
callStreamingClient ::
  (MonadIO m, MonadLogger m, NFData a) =>
  ClientEnv ->
  Streaming.ClientM a ->
  m (Either (CircuitBreakerError Servant.ClientError) a)
callStreamingClient env func = do
  forM_ (clientEnvTokenLimiter env) $ \limiter -> liftIO (waitDebit limiter 1)
  let ClientRetryPolicy policy = clientEnvRetryPolicy env
  runStreamingClientMWithRetries (clientEnvLogPolicy env) (clientEnvCircuitBreaker env) (clientEnvFailureBudget env) (clientEnvErrorLogLevel env) policy func (clientEnvBase env)

-- | What the env has to say about its dependency right now, as
-- 'Network.HTTP.Client.Env.peekHttpEnv' says it.
peekClientEnv :: (MonadIO m) => ClientEnv -> m HttpEnvReport
peekClientEnv env = do
  circuit <- traverse peekCircuitBreaker (clientEnvCircuitBreaker env)
  budget <- traverse peekFailureBudget (clientEnvFailureBudget env)
  pure
    HttpEnvReport
      { httpEnvReportCircuit = circuit,
        httpEnvReportFailureBudget = budget
      }
