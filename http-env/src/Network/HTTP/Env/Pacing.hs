-- | Pacing requests per key, such as per account of a dependency that meters
-- each account separately, at a rate the dependency's answers can correct.
module Network.HTTP.Env.Pacing
  ( KeyedLimiters,
    newKeyedLimiters,
    keyedLimiter,
    observeRequestsPerHour,
    requestsPerHourConfig,
    requestTokenCost,
  )
where

import Control.Concurrent.TokenLimiter.Concurrent
  ( Count,
    TokenLimitConfig (..),
    TokenLimiter (..),
    makeTokenLimiter,
  )
import Control.Monad (when)
import Data.Hashable (Hashable)
import qualified StmContainers.Map as StmMap
import UnliftIO

-- | A token limiter per key, made on first use.
data KeyedLimiters k = KeyedLimiters
  { -- | The rate a key is paced at until the dependency says otherwise.
    keyedLimitersRequestsPerHour :: !Count,
    keyedLimitersMap :: !(StmMap.Map k TokenLimiter)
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
keyedLimiter :: (MonadIO m, Hashable k) => KeyedLimiters k -> k -> m TokenLimiter
keyedLimiter limiters key = liftIO $ do
  let limiterMap = keyedLimitersMap limiters
  fresh <- makeTokenLimiter $ requestsPerHourConfig (keyedLimitersRequestsPerHour limiters)
  atomically $ do
    existing <- StmMap.lookup key limiterMap
    case existing of
      Just limiter -> pure limiter
      Nothing -> do
        StmMap.insert fresh key limiterMap
        pure fresh

-- | Take the dependency's word for what a key is allowed, such as
-- 'Network.HTTP.Env.RateLimit.rateLimitLimit'.
--
-- The limiter is replaced only when the rate differs, so that repeating what
-- it already knew does not refill its bucket.
observeRequestsPerHour :: (MonadIO m, Hashable k) => KeyedLimiters k -> k -> Count -> m ()
observeRequestsPerHour limiters key requestsPerHour = liftIO $ do
  let limiterMap = keyedLimitersMap limiters
  fresh <- makeTokenLimiter $ requestsPerHourConfig requestsPerHour
  atomically $ do
    existing <- StmMap.lookup key limiterMap
    let paced = fmap (tokenLimitConfigTokensPerSecond . tokenLimiterConfig) existing
    when (paced /= Just (tokenLimitConfigTokensPerSecond (tokenLimiterConfig fresh))) $
      StmMap.insert fresh key limiterMap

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
