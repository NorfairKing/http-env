{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

-- | Retrying servant client calls, and the single place a 'ClientError' becomes
-- a value the rest of an application can hold.
--
-- [tag:NoUnscrubbedClientError] Every 'ClientError' handed out of this module
-- has been through 'scrubClientError', for the same reason
-- [ref:NoUnscrubbedHttpException] scrubs at its boundary: a 'ClientError'
-- carries the request we sent, so rendering an unscrubbed one publishes
-- whatever credential authenticated it. Callers render these errors in their
-- own log messages, and a rule that each must scrub first is one that gets
-- forgotten.
module Servant.Client.Retry
  ( runClientMWithRetries,
    runStreamingClientMWithRetries,
    runClientMWithRetries',
    shouldRetryClientError,
    describeClientFault,

    -- * Exported for testing
    scrubClientError,
  )
where

import Control.CircuitBreaker
import Control.CircuitBreaker.Retry (retryingWithCircuitBreaker)
import Control.DeepSeq (NFData)
import Control.Exception (SomeException, fromException, toException)
import Control.FailureBudget (FailureBudgetEnv)
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Logger.CallStack
import Control.Retry
import Data.Foldable (toList)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import qualified Data.Text as Text
import Network.HTTP.Client.LogPolicy (LogPolicy, scrubHeadersForLogging, scrubHttpException)
import Network.HTTP.Client.Retry
import Network.HTTP.Types.Header (Header)
import qualified Servant.Client as Oneshot
import qualified Servant.Client.Core as Core
import qualified Servant.Client.Streaming as Streaming
import Text.Show.Pretty

-- | The first argument assigns a log level to each client error. The terminal
-- outcome is logged at that level, so the caller decides how loud each error is:
-- 'LevelError' for a genuine fault, or a lower level (e.g. 'LevelWarn') for an
-- expected outcome such as a cache upstream's 404 miss, which then stays visible
-- in the logs without generating error-level alerts. This is purely a logging
-- decision and is independent of retrying: a retryable error (5xx, connection
-- failure) is still retried regardless of its level, governed by
-- 'shouldRetryClientError'. The generic transport has no opinion on severity;
-- pass @const 'LevelError'@ to treat every error as a fault.
--
-- Each attempt goes through the circuit breaker, so the breaker counts requests
-- rather than whole retried calls (see 'Control.CircuitBreaker.Retry'). Pass
-- 'Nothing' for a dependency guarded by no breaker, and for one whose failures
-- count against no failure budget.
runClientMWithRetries :: (MonadIO m, MonadLogger m) => LogPolicy -> Maybe CircuitBreakerEnv -> Maybe FailureBudgetEnv -> (Oneshot.ClientError -> LogLevel) -> RetryPolicyM m -> Oneshot.ClientM a -> Oneshot.ClientEnv -> m (Either (CircuitBreakerError Oneshot.ClientError) a)
runClientMWithRetries logPolicy mBreaker mBudget errorLogLevel = runClientMWithRetries' logPolicy mBreaker mBudget errorLogLevel Oneshot.runClientM

runStreamingClientMWithRetries :: (MonadIO m, MonadLogger m, NFData a) => LogPolicy -> Maybe CircuitBreakerEnv -> Maybe FailureBudgetEnv -> (Oneshot.ClientError -> LogLevel) -> RetryPolicyM m -> Streaming.ClientM a -> Streaming.ClientEnv -> m (Either (CircuitBreakerError Oneshot.ClientError) a)
runStreamingClientMWithRetries logPolicy mBreaker mBudget errorLogLevel = runClientMWithRetries' logPolicy mBreaker mBudget errorLogLevel Streaming.runClientM

runClientMWithRetries' :: (MonadIO m, MonadLogger m) => LogPolicy -> Maybe CircuitBreakerEnv -> Maybe FailureBudgetEnv -> (Oneshot.ClientError -> LogLevel) -> (cm a -> env -> IO (Either Oneshot.ClientError a)) -> RetryPolicyM m -> cm a -> env -> m (Either (CircuitBreakerError Oneshot.ClientError) a)
runClientMWithRetries' logPolicy mBreaker mBudget errorLogLevel runner policy func clientEnv = do
  result <-
    retryingWithCircuitBreaker mBreaker mBudget policy (describeClientFault logPolicy) $ \rs -> do
      let num = succ $ rsIterNumber rs
      when (num > 1) $ logDebug $ Text.pack $ unwords ["Attempt", show @Int num]
      -- The runner can throw a connection-level exception rather than
      -- returning it as a 'ConnectionError' (e.g. streaming, or an error
      -- the underlying manager raises). Fold those into an in-band,
      -- retriable 'ConnectionError' so a transient outage is retried and
      -- surfaced like any other client error instead of escaping.
      -- 'catchConnectionException' catches only genuine connection failures,
      -- so this fold to 'ConnectionError' is faithful; a non-connection
      -- exception (a bug, an 'error') propagates rather than being mislabelled.
      errOrResult <-
        liftIO $ do
          errOrThrow <- catchConnectionException logPolicy (runner func clientEnv)
          pure $ case errOrThrow of
            Left someException -> Left (Oneshot.ConnectionError someException)
            Right res -> res
      -- Trace every failed attempt at warn, whatever level the caller assigns
      -- the terminal outcome.
      -- A faulty one is logged by 'retryingWithCircuitBreaker', so only the
      -- others are logged here.
      case errOrResult of
        Right _ -> pure ()
        Left err | shouldRetryClientError err -> pure ()
        Left err ->
          logWarn $
            Text.pack $
              unlines
                [ unwords
                    [ "Servant request failed:",
                      concat ["(attempt ", show @Int num, ")"],
                      ppShow @Oneshot.ClientError (scrubClientError logPolicy err)
                    ]
                ]
      pure errOrResult
  case result of
    -- The breaker rejected the call, so nothing was attempted and there is no
    -- outcome of our own to report. The breaker logged when it opened.
    Left CircuitBreakerErrorOpen -> pure (Left CircuitBreakerErrorOpen)
    -- Log the terminal outcome at the level the caller assigned to this error:
    -- error for a genuine fault, a lower level (e.g. warn) for an expected
    -- outcome such as a cache upstream's 404 miss, so expected outcomes stay
    -- visible without generating error-level alerts.
    Left (CircuitBreakerErrorUnderlying err) -> do
      -- Scrub before both the log and the return, so a caller that renders the
      -- error itself cannot publish a credential either
      -- ([ref:NoUnscrubbedClientError]). Scrubbing only rewrites headers, so
      -- the status code and body a caller switches on are untouched.
      let scrubbed = scrubClientError logPolicy err
      logOther (errorLogLevel scrubbed) $ Text.pack $ unwords ["Servant request failed:", ppShow @Oneshot.ClientError scrubbed]
      pure $ Left $ CircuitBreakerErrorUnderlying scrubbed
    Right a -> pure $ Right a

-- | Apply a header-logging policy ('scrubHeadersForLogging') to a
-- 'Oneshot.ClientError' before it is rendered into a log.
--
-- A 'ClientError' carries the request that was sent, headers and all, so showing one
-- verbatim publishes whatever credential authenticated that request, in a header
-- of the application's own as much as in a standard one.
--
-- Note that a connection failure carries a /second/ copy of the request, inside
-- http-client's 'HTTP.HttpException', which is why 'Oneshot.ConnectionError' is
-- not simply passed through. http-client shows a request's headers in full
-- except for the ones in its own @redactHeaders@ field, which by default is
-- just @Authorization@ and so would not cover any other credential header.
scrubClientError :: LogPolicy -> Oneshot.ClientError -> Oneshot.ClientError
scrubClientError policy = \case
  Oneshot.FailureResponse request response ->
    Oneshot.FailureResponse (scrubRequest policy request) (scrubResponse policy response)
  Oneshot.DecodeFailure msg response ->
    Oneshot.DecodeFailure msg (scrubResponse policy response)
  Oneshot.UnsupportedContentType mediaType response ->
    Oneshot.UnsupportedContentType mediaType (scrubResponse policy response)
  Oneshot.InvalidContentTypeHeader response ->
    Oneshot.InvalidContentTypeHeader (scrubResponse policy response)
  Oneshot.ConnectionError e -> Oneshot.ConnectionError (scrubConnectionException policy e)

scrubRequest :: LogPolicy -> Core.RequestF body path -> Core.RequestF body path
scrubRequest policy request =
  request {Core.requestHeaders = scrubHeaderSeq policy (Core.requestHeaders request)}

scrubResponse :: LogPolicy -> Core.ResponseF body -> Core.ResponseF body
scrubResponse policy response =
  response {Core.responseHeaders = scrubHeaderSeq policy (Core.responseHeaders response)}

scrubHeaderSeq :: LogPolicy -> Seq Header -> Seq Header
scrubHeaderSeq policy = Seq.fromList . scrubHeadersForLogging policy . toList

-- | The exception behind a connection failure, with any request it carries put
-- through the header policy.
scrubConnectionException :: LogPolicy -> SomeException -> SomeException
scrubConnectionException policy e = case fromException e of
  Just httpException -> toException (scrubHttpException policy httpException)
  Nothing -> e

-- | What about an attempt's result says the server, or the connection to it,
-- is faulty, which is both what counts toward opening the breaker and what is
-- worth retrying.
--
-- A 'Oneshot.ConnectionError' or a 5xx 'Oneshot.FailureResponse' is.
-- Everything else is not: a 2xx, a 4xx (the server is up, it just said no),
-- or a decode or content-type error (the server did respond).
describeClientFault :: LogPolicy -> Either Oneshot.ClientError a -> Maybe String
describeClientFault logPolicy = \case
  Left err
    | shouldRetryClientError err -> Just (ppShow @Oneshot.ClientError (scrubClientError logPolicy err))
    | otherwise -> Nothing
  Right _ -> Nothing

shouldRetryClientError :: Oneshot.ClientError -> Bool
shouldRetryClientError = \case
  Oneshot.FailureResponse _ response -> shouldRetryStatusCode $ Oneshot.responseStatusCode response
  Oneshot.DecodeFailure _ _ -> False
  Oneshot.UnsupportedContentType _ _ -> False
  Oneshot.InvalidContentTypeHeader _ -> False
  Oneshot.ConnectionError _ -> True
