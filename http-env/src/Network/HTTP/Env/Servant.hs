-- | Start here for servant-client: everything in "Network.HTTP.Env", and a
-- servant 'ClientEnv' that shares an 'HttpEnv''s layers.
module Network.HTTP.Env.Servant
  ( module Network.HTTP.Env,

    -- * Servant
    ClientEnv,
    servantClientEnv,
    callClient,
    callStreamingClient,
    peekClientEnv,
  )
where

import Network.HTTP.Env
import Servant.Client.Env (ClientEnv, callClient, callStreamingClient, peekClientEnv, servantClientEnv)
