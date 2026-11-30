-- | Pacing requests per key, such as per account of a dependency that meters
-- each account separately, at a rate the dependency's answers can correct.
module Network.HTTP.Env.Pacing
  ( RequestLimiter,
    newRequestLimiter,
    waitForRequest,
    requestLimiterTokenLimiter,
    repaceRequestLimiter,
    KeyedLimiters,
    newKeyedLimiters,
    keyedLimiter,
    observeRequestsPerHour,
    requestsPerHourConfig,
    requestTokenCost,
  )
where

import Control.Concurrent.TokenLimiter.Concurrent
  ( Count,
    MonotonicDiffNanos,
    TokenLimitConfig (..),
    TokenLimiter (..),
    makeTokenLimiter,
    waitDebit,
  )
import Control.Monad (when)
import Data.Hashable (Hashable)
import qualified StmContainers.Map as StmMap
import UnliftIO

-- | A token limiter that one request debits a request's worth of tokens
-- from, so that its rate is in requests per hour.
-- Repacing it repaces every holder, such as an env it was handed to.
newtype RequestLimiter = RequestLimiter (TVar TokenLimiter)
  deriving (Eq)

-- | A full limiter that refills at the given number of requests per hour.
newRequestLimiter :: (MonadIO m) => Count -> m RequestLimiter
newRequestLimiter requestsPerHour = liftIO $ do
  limiter <- makeTokenLimiter (requestsPerHourConfig requestsPerHour)
  RequestLimiter <$> newTVarIO limiter

-- | Wait until one more request may go; how long it waited, if at all.
waitForRequest :: (MonadIO m) => RequestLimiter -> m (Maybe MonotonicDiffNanos)
waitForRequest (RequestLimiter var) = liftIO $ do
  limiter <- readTVarIO var
  waitDebit limiter requestTokenCost

-- | The token limiter underneath now, to inspect.
requestLimiterTokenLimiter :: (MonadIO m) => RequestLimiter -> m TokenLimiter
requestLimiterTokenLimiter (RequestLimiter var) = readTVarIO var

-- | Pace at a new number of requests per hour, starting full.
-- Nothing changes when the rate is the one already paced at, so that
-- repeating it does not refill the bucket.
repaceRequestLimiter :: (MonadIO m) => RequestLimiter -> Count -> m ()
repaceRequestLimiter (RequestLimiter var) requestsPerHour = liftIO $ do
  fresh <- makeTokenLimiter (requestsPerHourConfig requestsPerHour)
  let pacedAt :: TokenLimiter -> Count
      pacedAt = tokenLimitConfigTokensPerSecond . tokenLimiterConfig
  atomically $ do
    current <- readTVar var
    when (pacedAt current /= pacedAt fresh) $ writeTVar var fresh

-- | A token limiter per key, made on first use.
data KeyedLimiters k = KeyedLimiters
  { -- | The rate a key is paced at until the dependency says otherwise.
    keyedLimitersRequestsPerHour :: !Count,
    keyedLimitersMap :: !(StmMap.Map k RequestLimiter)
  }

-- | Limiters that pace a new key at the given rate until told otherwise.
newKeyedLimiters :: (MonadIO m) => Count -> m (KeyedLimiters k)
newKeyedLimiters requestsPerHour = do
  limiterMap <- liftIO StmMap.newIO
  pure
    KeyedLimiters
      { keyedLimitersRequestsPerHour = requestsPerHour,
        keyedLimitersMap = limiterMap
      }

-- | The limiter of a key, the same one every time for the same key.
keyedLimiter :: (MonadIO m, Hashable k) => KeyedLimiters k -> k -> m RequestLimiter
keyedLimiter limiters key = liftIO $ do
  let limiterMap = keyedLimitersMap limiters
  fresh <- newRequestLimiter (keyedLimitersRequestsPerHour limiters)
  atomically $ do
    existing <- StmMap.lookup key limiterMap
    case existing of
      Just limiter -> pure limiter
      Nothing -> do
        StmMap.insert fresh key limiterMap
        pure fresh

-- | Take the dependency's word for what a key is allowed, such as
-- 'Network.HTTP.Env.RateLimit.rateLimitLimit', with 'repaceRequestLimiter'.
observeRequestsPerHour :: (MonadIO m, Hashable k) => KeyedLimiters k -> k -> Count -> m ()
observeRequestsPerHour limiters key requestsPerHour = do
  limiter <- keyedLimiter limiters key
  repaceRequestLimiter limiter requestsPerHour

-- | A limiter that refills at the given number of requests per hour, starting
-- full with a burst of fifty.
requestsPerHourConfig :: Count -> TokenLimitConfig
requestsPerHourConfig requestsPerHour =
  let burst :: Count
      burst = requestBurst * requestTokenCost
   in TokenLimitConfig
        { tokenLimitConfigInitialTokens = burst,
          tokenLimitConfigMaxTokens = burst,
          -- At least one, because a rate of zero never refills.
          tokenLimitConfigTokensPerSecond = max 1 requestsPerHour
        }

-- | What one request costs: an hour's worth of seconds, so that the rate in
-- tokens per second is the rate in requests per hour.
requestTokenCost :: Count
requestTokenCost = 3600

-- | How many requests may go back to back.
requestBurst :: Count
requestBurst = 50
