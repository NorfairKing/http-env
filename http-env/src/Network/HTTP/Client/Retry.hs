{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

-- | Retrying HTTP requests, and the single place an 'HttpException' becomes a
-- value the rest of an application can hold.
--
-- [tag:NoUnscrubbedHttpException] Every 'HttpException' handed out of this
-- module has been through 'scrubHttpException', so no caller has to remember
-- to scrub one before rendering it. This matters because an 'HttpException'
-- carries the request that produced it, and showing one prints that request's
-- headers -- credentials included, since http-client's own redaction knows
-- only about @Authorization@. An application may render these in many
-- places, and requiring each to scrub first is a rule that gets forgotten the
-- first time someone adds another.
--
-- This is a guarantee about the exceptions /this module/ produces, which is
-- not all of them: a client library may build its own, and those reach an
-- application without passing through here.
--
-- The obligation this leaves is narrow and local: an 'HttpException' must not
-- escape this module by any path that skips 'catchAsHttpException' or
-- 'catchConnectionException', and a new client library that constructs its own
-- must scrub where it folds that exception into an error value.
module Network.HTTP.Client.Retry
  ( httpLbsWithRetry,
    catchAsHttpException,
    catchConnectionException,
    shouldRetryStatusCode,
    describeHttpFault,
    shouldRetryHttpResponse,
    shouldRetryHttpException,
  )
where

import Control.CircuitBreaker
import Control.CircuitBreaker.Retry (retryingWithCircuitBreaker)
import Control.FailureBudget (FailureBudgetEnv)
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Logger.CallStack
import Control.Retry
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as Text
import Network.HTTP.Client as HTTP
import Network.HTTP.Client.Internal as HTTP
import Network.HTTP.Client.LogPolicy (LogPolicy, renderHttpExceptionForLogging, renderResponseForLogging, scrubHttpException, scrubUriForLogging)
import Network.HTTP.Types as HTTP
import Network.URI (URI)
import UnliftIO

-- | Perform an HTTP request, retrying it and running each attempt through the
-- circuit breaker, so that the breaker counts requests rather than whole
-- retried calls (see 'Control.CircuitBreaker.Retry').
--
-- 'Nothing' is for a dependency guarded by no breaker, which then retries the
-- same way and never answers 'CircuitBreakerErrorOpen'.
httpLbsWithRetry ::
  (MonadLogger m, MonadUnliftIO m) =>
  LogPolicy ->
  Maybe CircuitBreakerEnv ->
  Maybe FailureBudgetEnv ->
  RetryPolicyM m ->
  HTTP.Request ->
  HTTP.Manager ->
  m (Either (CircuitBreakerError HttpException) (HTTP.Response LB.ByteString))
httpLbsWithRetry logPolicy mBreaker mBudget policy request man =
  retryingWithCircuitBreaker mBreaker mBudget policy (describeHttpFault logPolicy) $ \retryStatus ->
    catchAsHttpException logPolicy request (tryHttpOnce logPolicy retryStatus request man)

-- | Run an action, folding the exceptions an HTTP client request can throw into
-- @'Left' 'HttpException'@ tagged against the given request -- an 'IOError',
-- http-client's own @HttpExceptionContentWrapper@, or a plain 'HttpException'.
-- Asynchronous exceptions propagate.
--
-- An 'ErrorCall' propagates too.
-- It is a bug in whatever called 'error', not a request that failed, and an
-- in-band failure here is retried and counted against a circuit breaker as
-- evidence that the server is down.
--
-- The exception handed back is scrubbed ([ref:NoUnscrubbedHttpException]).
catchAsHttpException :: (MonadUnliftIO m) => LogPolicy -> Request -> m a -> m (Either HttpException a)
catchAsHttpException logPolicy request action =
  fmap (first (scrubHttpException logPolicy)) $
    (Right <$> action)
      `catches` [ Handler $ \e ->
                    pure
                      ( Left
                          ( HttpExceptionRequest
                              request
                              (InternalException (SomeException (e :: IOError)))
                          )
                      ),
                  Handler $ \e -> pure (Left (toHttpException request e)),
                  Handler $ \e -> pure (Left (e :: HttpException))
                ]

-- | Catch the /connection-level/ exceptions an HTTP client can throw instead of
-- returning them -- a plain 'HttpException', or a lower-level socket
-- 'IOException' -- and hand the exception back as a 'SomeException' for the
-- caller to fold into its own error type.
--
-- Only these two are caught, because callers of this helper report what it
-- catches as a connection error, and not every exception is one: a client
-- library's 'error' ('ErrorCall'), for instance, is a bug, not a connection
-- failure, so it is left to propagate. Asynchronous exceptions are re-thrown
-- too -- UnliftIO's 'catches' only runs a handler for a /synchronous/ exception
-- of a matching type.
--
-- (For callers that do have a 'Request' and want an 'HttpException' back, and
-- that also handle http-client's request-specific @HttpExceptionContentWrapper@,
-- use 'catchAsHttpException'.)
--
-- The exception handed back is scrubbed ([ref:NoUnscrubbedHttpException]). An
-- 'IOException' carries no request of ours, so there is nothing to scrub there.
catchConnectionException :: (MonadUnliftIO m) => LogPolicy -> m a -> m (Either SomeException a)
catchConnectionException logPolicy action =
  (Right <$> action)
    `catches` [ Handler $ \e -> pure (Left (toException (scrubHttpException logPolicy (e :: HttpException)))),
                Handler $ \e -> pure (Left (toException (e :: IOException)))
              ]

tryHttpOnce ::
  (MonadLogger m, MonadIO m) =>
  LogPolicy ->
  RetryStatus ->
  HTTP.Request ->
  HTTP.Manager ->
  m (HTTP.Response LB.ByteString)
tryHttpOnce logPolicy retryStatus request man = do
  -- Never the raw 'getUri': an OAuth2 token endpoint takes the client secret
  -- and the user's refresh token as query parameters, so logging the URI as it
  -- stands writes both to the journal.
  let loggedUri = scrubUriForLogging logPolicy (getUri request)
  when (rsIterNumber retryStatus > 0) $
    logWarn $
      Text.pack $
        unwords
          [ "Retrying request",
            show @URI loggedUri,
            "iteration",
            show @Int (rsIterNumber retryStatus)
          ]
  logInfo $ Text.pack $ unwords [concat [show @ByteString (method request), "-ing"], show @URI loggedUri]
  response <- liftIO $ httpLbs request man
  let c = HTTP.statusCode (responseStatus response)
  -- A status that says the server is faulty is logged by
  -- 'retryingWithCircuitBreaker', with the response, so only the others are
  -- logged here.
  when (c >= 400 && not (shouldRetryHttpResponse response)) $
    logWarn $
      Text.pack $
        unwords [show @Int c, "status code while fetching", show @URI loggedUri]
  pure response

-- | What about an attempt's result says the server, or the connection to it, is
-- faulty, which is both what counts toward opening the breaker and what is
-- worth retrying.
--
-- A connection-level failure or a 5xx is.
-- A 2xx or 4xx is not: the server is up, and a 4xx is just a "no".
describeHttpFault :: LogPolicy -> Either HttpException (Response LB.ByteString) -> Maybe String
describeHttpFault logPolicy = \case
  Left exception
    | shouldRetryHttpException exception -> Just (renderHttpExceptionForLogging logPolicy exception)
    | otherwise -> Nothing
  Right response
    | shouldRetryHttpResponse response -> Just (renderResponseForLogging logPolicy response)
    | otherwise -> Nothing

shouldRetryHttpResponse :: Response LB.ByteString -> Bool
shouldRetryHttpResponse response =
  shouldRetryStatusCode $ responseStatus response

shouldRetryStatusCode :: Status -> Bool
shouldRetryStatusCode status =
  let c = HTTP.statusCode status
   in c >= 500 && c < 600

shouldRetryHttpException :: HttpException -> Bool
shouldRetryHttpException = \case
  InvalidUrlException _ _ -> False
  HttpExceptionRequest _ exceptionContent -> case exceptionContent of
    StatusCodeException response _ -> shouldRetryStatusCode (responseStatus response)
    ResponseTimeout -> True
    ConnectionTimeout -> True
    ConnectionFailure _ -> True
    InternalException _ -> True
    ProxyConnectException _ _ _ -> True
    NoResponseDataReceived -> True
    ResponseBodyTooShort _ _ -> True
    InvalidChunkHeaders -> True
    IncompleteHeaders -> True
    HttpZlibException _ -> True
    ConnectionClosed -> True
    _ -> False
