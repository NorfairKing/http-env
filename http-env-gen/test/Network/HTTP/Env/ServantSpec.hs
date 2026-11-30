{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Network.HTTP.Env.ServantSpec (spec) where

import Control.Monad.Logger.CallStack (LogLevel (..), runNoLoggingT)
import Data.Proxy (Proxy (..))
import Network.HTTP.Client (newManager)
import Network.HTTP.Env.Servant
import Network.HTTP.Types (status200)
import Network.Wai (responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import Servant.API (Get, JSON)
import Servant.Client (BaseUrl (..), Scheme (Http), client)
import Test.Syd

spec :: Spec
spec =
  describe "Network.HTTP.Env.Servant" $
    it "is enough to make a servant client env and call a dependency through it" $ do
      man <- newManager (tlsManagerSettingsWithMaxHeaderLength 65536)
      httpEnv <- runNoLoggingT (newHttpEnv (HttpEnvName "test") defaultHttpEnvSettings defaultLogPolicy man)
      Warp.testWithApplication (pure (\_ respond -> respond (responseLBS status200 [("Content-Type", "application/json")] "1"))) $ \serverPort -> do
        let clientEnv = servantClientEnv httpEnv (BaseUrl Http "127.0.0.1" serverPort "") (const LevelError)
        result <- runNoLoggingT (callClient clientEnv (client (Proxy @(Get '[JSON] Int))))
        result `shouldBe` Right 1
