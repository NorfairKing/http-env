-- | Start here: call an HTTP dependency through an env that holds its
-- retries, circuit breaker, failure budget, rate limiting and log policy.
--
-- Parse an 'HttpEnvSettings', build one 'HttpEnv' per dependency with
-- 'newHttpEnv', and call it with 'httpCall'.
-- For servant-client, start from "Network.HTTP.Env.Servant" instead.
module Network.HTTP.Env
  ( -- * Settings
    HttpEnvSettings (..),
    defaultHttpEnvSettings,
    Backoff (..),
    HttpEnvOverrides (..),
    noHttpEnvOverrides,
    httpEnvOverridesParser,
    resolveHttpEnvSettings,
    RateLimitHeaders (..),

    -- * Making an env
    newHttpEnv,
    HttpEnv,
    tlsManagerSettingsWithMaxHeaderLength,
    withUserAgent,
    LogPolicy (..),
    defaultLogPolicy,

    -- * Calling
    httpCall,
    HttpEnvError (..),
    httpEnvErrorCircuitBreakerError,

    -- * Inspecting
    peekHttpEnv,
    HttpEnvReport (..),
    httpEnvSamples,
  )
where

import Network.HTTP.Client.Env (HttpEnv, HttpEnvError (..), HttpEnvReport (..), httpCall, httpEnvErrorCircuitBreakerError, peekHttpEnv)
import Network.HTTP.Client.LogPolicy (LogPolicy (..), defaultLogPolicy)
import Network.HTTP.Client.Manager (tlsManagerSettingsWithMaxHeaderLength, withUserAgent)
import Network.HTTP.Client.Metrics (httpEnvSamples)
import Network.HTTP.Client.OptParse
  ( Backoff (..),
    HttpEnvOverrides (..),
    HttpEnvSettings (..),
    defaultHttpEnvSettings,
    httpEnvOverridesParser,
    newHttpEnv,
    noHttpEnvOverrides,
    resolveHttpEnvSettings,
  )
import Network.HTTP.Client.RateLimit (RateLimitHeaders (..))
