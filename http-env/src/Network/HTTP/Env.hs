-- | Call each HTTP dependency through an env that holds its retries, circuit
-- breaker, failure budget, rate limiting and log policy.
--
-- Start here. For servant-client, start from "Network.HTTP.Env.Servant".
--
-- = Usage
--
-- Make one env per dependency, and make every call to it through that env:
--
-- > import Control.Monad.IO.Class (liftIO)
-- > import Control.Monad.Logger (runStderrLoggingT)
-- > import Network.HTTP.Client (newManager, parseUrlThrow)
-- > import Network.HTTP.Env
-- >
-- > main :: IO ()
-- > main = runStderrLoggingT $ do
-- >   manager <- liftIO $ newManager (withUserAgent "my-app" (tlsManagerSettingsWithMaxHeaderLength 65536))
-- >   env <- newHttpEnv "example" defaultHttpEnvSettings defaultLogPolicy manager
-- >   request <- liftIO $ parseUrlThrow "https://example.com/api"
-- >   result <- httpCall env request
-- >   case result of
-- >     Right response -> ...
-- >     Left HttpEnvErrorCircuitOpen -> ...
-- >     Left (HttpEnvErrorRateLimited wait _) -> ...
-- >     Left (HttpEnvErrorFailed exception) -> ...
--
-- Build requests with 'Network.HTTP.Client.parseUrlThrow', so that a refusal is
-- an exception the env can classify.
--
-- = Settings
--
-- Parse one global t'HttpEnvSettings' with opt-env-conf, with its defaults,
-- and one t'HttpEnvOverrides' per dependency with
-- 'httpEnvOverridesParser', defaulting to what the application chooses for that
-- dependency. 'resolveHttpEnvSettings' combines the two:
--
-- > data Settings = Settings {settingsHttp :: HttpEnvSettings, settingsGitHubHttp :: HttpEnvOverrides}
-- >
-- > instance HasParser Settings where
-- >   settingsParser =
-- >     Settings
-- >       <$> subSettings "http"
-- >       <*> subAll "github" (subAll "http" (httpEnvOverridesParser noHttpEnvOverrides))
-- >
-- > gitHubSettings :: Settings -> HttpEnvSettings
-- > gitHubSettings settings = resolveHttpEnvSettings (settingsHttp settings) (settingsGitHubHttp settings)
module Network.HTTP.Env
  ( -- * Settings
    HttpEnvSettings (..),
    defaultHttpEnvSettings,
    Attempts (..),
    Backoff (..),
    CircuitBreakerSettings (..),
    FailureBudgetSettings (..),
    HttpEnvOverrides (..),
    noHttpEnvOverrides,
    httpEnvOverridesParser,
    resolveHttpEnvSettings,
    RateLimitHeaders (..),

    -- * Making an env

    -- | One per dependency, each with a breaker and a budget of its own.
    newHttpEnv,
    HttpEnv,
    tlsManagerSettingsWithMaxHeaderLength,
    withUserAgent,
    LogPolicy (..),
    defaultLogPolicy,

    -- * Calling

    -- | A spent quota is told apart only for an env whose settings choose
    -- t'RateLimitHeaders'.
    httpCall,
    HttpEnvError (..),
    httpEnvErrorCircuitBreakerError,
    CircuitBreakerError (..),

    -- * Inspecting

    -- | What an env's breaker and budget say, for a dashboard or a person.
    -- Reading does not count as a call.
    peekHttpEnv,
    HttpEnvReport (..),
    CircuitReport (..),
    FailureBudgetReport (..),
    FailureBudgetStatus (..),
    httpEnvSamples,
  )
where

import Control.CircuitBreaker (CircuitBreakerError (..), CircuitBreakerSettings (..), CircuitReport (..))
import Control.CircuitBreaker.Retry (Attempts (..))
import Control.FailureBudget (FailureBudgetReport (..), FailureBudgetSettings (..), FailureBudgetStatus (..))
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
