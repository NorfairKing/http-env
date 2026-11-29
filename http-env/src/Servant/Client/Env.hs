{-# LANGUAGE RankNTypes #-}

-- | The servant analogue of 'Network.HTTP.Client.Env'.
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

-- | A retry policy usable in any 'MonadIO'.
newtype ClientRetryPolicy = ClientRetryPolicy (forall m. (MonadIO m) => RetryPolicyM m)

-- | Servant's 'Servant.ClientEnv' plus the layers every call goes through.
data ClientEnv = ClientEnv
  { clientEnvBase :: !Servant.ClientEnv,
    clientEnvRetryPolicy :: !ClientRetryPolicy,
    clientEnvCircuitBreaker :: !(Maybe CircuitBreakerEnv),
    clientEnvFailureBudget :: !(Maybe FailureBudgetEnv),
    clientEnvTokenLimiter :: !(Maybe TokenLimiter),
    -- | The log level of a call's final error.
    clientEnvErrorLogLevel :: !(Servant.ClientError -> LogLevel),
    clientEnvLogPolicy :: !LogPolicy
  }

-- | A 'ClientEnv' for a base URL, sharing every layer of the given 'HttpEnv'.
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

-- | Run a one-shot servant request through the env's layers.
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

-- | As 'Network.HTTP.Client.Env.peekHttpEnv'.
peekClientEnv :: (MonadIO m) => ClientEnv -> m HttpEnvReport
peekClientEnv env = do
  circuit <- traverse peekCircuitBreaker (clientEnvCircuitBreaker env)
  budget <- traverse peekFailureBudget (clientEnvFailureBudget env)
  pure
    HttpEnvReport
      { httpEnvReportCircuit = circuit,
        httpEnvReportFailureBudget = budget
      }
