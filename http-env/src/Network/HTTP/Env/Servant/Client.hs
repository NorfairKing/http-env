{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}

-- | The servant analogue of 'Network.HTTP.Env.HttpClient'.
module Network.HTTP.Env.Servant.Client
  ( ClientEnv (..),
    ClientRetryPolicy (..),
    servantClientEnv,
    peekClientEnv,
    callClient,
    callClientWith,
    callStreamingClient,
    callStreamingClientWith,
    clientErrorRateLimitWait,
  )
where

import Control.DeepSeq (NFData)
import Control.Monad (forM_)
import Control.Monad.IO.Class
import Control.Monad.Logger.CallStack
import Control.Retry (RetryPolicyM)
import Data.Foldable (toList)
import Data.Time (NominalDiffTime, UTCTime, getCurrentTime)
import Network.HTTP.Env.CircuitBreaker
import Network.HTTP.Env.FailureBudget (FailureBudgetEnv, peekFailureBudget)
import Network.HTTP.Env.HttpClient (HttpEnv (..), HttpEnvError, HttpEnvReport (..), HttpRetryPolicy (..), httpEnvError)
import Network.HTTP.Env.HttpClient.Retry (Repeatable (..))
import Network.HTTP.Env.LogPolicy (LogPolicy)
import Network.HTTP.Env.Pacing (RequestLimiter, waitForRequest)
import Network.HTTP.Env.RateLimit (RateLimitHeaders, isRateLimited, rateLimitWait)
import Network.HTTP.Env.Servant.Retry
  ( runClientMWithRetries,
    runStreamingClientMWithRetries,
  )
import qualified Network.HTTP.Types as HTTP (statusCode)
import qualified Servant.Client as Servant
import qualified Servant.Client.Streaming as Streaming

-- | A retry policy usable in any 'MonadIO'.
newtype ClientRetryPolicy = ClientRetryPolicy (forall m. (MonadIO m) => RetryPolicyM m)

-- | Servant's 'Servant.ClientEnv' plus the layers every call goes through.
data ClientEnv = ClientEnv
  { clientEnvBase :: !Servant.ClientEnv,
    clientEnvRetryPolicy :: !ClientRetryPolicy,
    clientEnvCircuitBreaker :: !(Maybe CircuitBreakerEnv),
    clientEnvFailureBudget :: !(Maybe FailureBudgetEnv),
    clientEnvRequestLimiter :: !(Maybe RequestLimiter),
    -- | The log level of a call's final error.
    clientEnvErrorLogLevel :: !(Servant.ClientError -> LogLevel),
    clientEnvLogPolicy :: !LogPolicy,
    -- | How the dependency says a quota is spent, if it does.
    clientEnvRateLimitHeaders :: !(Maybe RateLimitHeaders)
  }

-- | A t'ClientEnv' for a base URL, sharing every layer of the given t'HttpEnv'.
servantClientEnv :: HttpEnv -> Servant.BaseUrl -> (Servant.ClientError -> LogLevel) -> ClientEnv
-- Matched positionally so that a new field fails to compile here.
servantClientEnv (HttpEnv manager (HttpRetryPolicy policy) breaker budget limiter logPolicy rateLimitHeaders) baseUrl errorLogLevel =
  ClientEnv
    { clientEnvBase = Servant.mkClientEnv manager baseUrl,
      clientEnvRetryPolicy = ClientRetryPolicy policy,
      clientEnvCircuitBreaker = breaker,
      clientEnvFailureBudget = budget,
      clientEnvRequestLimiter = limiter,
      clientEnvErrorLogLevel = errorLogLevel,
      clientEnvLogPolicy = logPolicy,
      clientEnvRateLimitHeaders = rateLimitHeaders
    }

-- | Run a one-shot servant request through the env's layers.
-- A request whose method is not idempotent is sent again only if it never
-- left.
callClient ::
  (MonadIO m, MonadLogger m) =>
  ClientEnv ->
  Servant.ClientM a ->
  m (Either (HttpEnvError Servant.ClientError) a)
callClient = callClientWith RepeatableIfIdempotent

-- | 'callClient', saying whether the request may be sent again after a fault.
callClientWith ::
  (MonadIO m, MonadLogger m) =>
  Repeatable ->
  ClientEnv ->
  Servant.ClientM a ->
  m (Either (HttpEnvError Servant.ClientError) a)
callClientWith repeatable env func = do
  forM_ (clientEnvRequestLimiter env) waitForRequest
  let ClientRetryPolicy policy = clientEnvRetryPolicy env
  result <- runClientMWithRetries (clientEnvLogPolicy env) (clientEnvCircuitBreaker env) (clientEnvFailureBudget env) (clientEnvErrorLogLevel env) policy repeatable func (clientEnvBase env)
  classifyCallError env result

-- | Streaming counterpart of 'callClient'.
callStreamingClient ::
  (MonadIO m, MonadLogger m, NFData a) =>
  ClientEnv ->
  Streaming.ClientM a ->
  m (Either (HttpEnvError Servant.ClientError) a)
callStreamingClient = callStreamingClientWith RepeatableIfIdempotent

-- | Streaming counterpart of 'callClientWith'.
callStreamingClientWith ::
  (MonadIO m, MonadLogger m, NFData a) =>
  Repeatable ->
  ClientEnv ->
  Streaming.ClientM a ->
  m (Either (HttpEnvError Servant.ClientError) a)
callStreamingClientWith repeatable env func = do
  forM_ (clientEnvRequestLimiter env) waitForRequest
  let ClientRetryPolicy policy = clientEnvRetryPolicy env
  result <- runStreamingClientMWithRetries (clientEnvLogPolicy env) (clientEnvCircuitBreaker env) (clientEnvFailureBudget env) (clientEnvErrorLogLevel env) policy repeatable func (clientEnvBase env)
  classifyCallError env result

-- | Tell a spent quota apart from any other failure of a call.
classifyCallError :: (MonadIO m) => ClientEnv -> Either (CircuitBreakerError Servant.ClientError) a -> m (Either (HttpEnvError Servant.ClientError) a)
classifyCallError env result = do
  now <- liftIO getCurrentTime
  pure $ case result of
    Left err -> Left (httpEnvError (fmap clientErrorRateLimitWait (clientEnvRateLimitHeaders env)) now err)
    Right a -> Right a

-- | The wait, if this error is a refusal for a spent quota.
clientErrorRateLimitWait :: RateLimitHeaders -> UTCTime -> Servant.ClientError -> Maybe NominalDiffTime
clientErrorRateLimitWait convention now = \case
  Servant.FailureResponse _ response
    | isRateLimited convention (HTTP.statusCode (Servant.responseStatusCode response)) (toList (Servant.responseHeaders response)) ->
        Just $ rateLimitWait convention now (toList (Servant.responseHeaders response))
  Servant.FailureResponse _ _ -> Nothing
  Servant.DecodeFailure _ _ -> Nothing
  Servant.UnsupportedContentType _ _ -> Nothing
  Servant.InvalidContentTypeHeader _ -> Nothing
  Servant.ConnectionError _ -> Nothing

-- | As 'Network.HTTP.Env.HttpClient.peekHttpEnv'.
peekClientEnv :: (MonadIO m) => ClientEnv -> m HttpEnvReport
peekClientEnv env = do
  circuit <- traverse peekCircuitBreaker (clientEnvCircuitBreaker env)
  budget <- traverse peekFailureBudget (clientEnvFailureBudget env)
  pure
    HttpEnvReport
      { httpEnvReportCircuit = circuit,
        httpEnvReportFailureBudget = budget
      }
