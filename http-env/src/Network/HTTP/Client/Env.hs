{-# LANGUAGE RankNTypes #-}

-- | The manager and the layers every outgoing HTTP call goes through.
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

-- | A retry policy usable in any 'MonadIO'.
-- A newtype because a bare @forall@ field would need @ImpredicativeTypes@.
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

-- | The reset timeout of this env's breaker, or the default without one.
httpEnvResetTimeout :: HttpEnv -> NominalDiffTime
httpEnvResetTimeout =
  maybe
    (circuitBreakerSettingsResetTimeout defaultCircuitBreakerSettings)
    circuitBreakerResetTimeout
    . httpEnvCircuitBreaker

-- | Perform an HTTP request through the env's layers and read the whole body.
-- The token limiter is debited once per call, not per attempt.
httpCall ::
  (MonadLogger m, MonadUnliftIO m) =>
  HttpEnv ->
  Request ->
  m (Either (CircuitBreakerError HttpException) (Response LB.ByteString))
httpCall env request = do
  forM_ (httpEnvTokenLimiter env) $ \limiter -> liftIO $ waitDebit limiter 1
  let policy = case httpEnvRetryPolicy env of HttpRetryPolicy p -> p
  httpLbsWithRetry (httpEnvLogPolicy env) (httpEnvCircuitBreaker env) (httpEnvFailureBudget env) policy request (httpEnvManager env)

-- | What an env's breaker and failure budget say, 'Nothing' for an absent one.
data HttpEnvReport = HttpEnvReport
  { httpEnvReportCircuit :: !(Maybe CircuitReport),
    httpEnvReportFailureBudget :: !(Maybe FailureBudgetReport)
  }
  deriving (Show, Eq)

-- | What the env has to say right now, without counting as a call.
peekHttpEnv :: (MonadIO m) => HttpEnv -> m HttpEnvReport
peekHttpEnv env = do
  circuit <- traverse peekCircuitBreaker (httpEnvCircuitBreaker env)
  budget <- traverse peekFailureBudget (httpEnvFailureBudget env)
  pure
    HttpEnvReport
      { httpEnvReportCircuit = circuit,
        httpEnvReportFailureBudget = budget
      }
