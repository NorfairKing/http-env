{-# LANGUAGE OverloadedStrings #-}

module Network.HTTP.EnvSpec (spec) where

import Control.Monad.Logger.CallStack (runNoLoggingT)
import Network.HTTP.Client (newManager, parseUrlThrow, responseBody)
import Network.HTTP.Env
import Network.HTTP.Types (status200)
import Network.Wai (responseLBS)
import qualified Network.Wai.Handler.Warp as Warp
import Test.Syd

spec :: Spec
spec =
  describe "Network.HTTP.Env" $
    it "is enough to make an env and call a dependency through it" $ do
      man <- newManager (withUserAgent "http-env-test" (tlsManagerSettingsWithMaxHeaderLength 65536))
      env <- runNoLoggingT (newHttpEnv (HttpEnvName "test") defaultHttpEnvSettings defaultLogPolicy man)
      Warp.testWithApplication (pure (\_ respond -> respond (responseLBS status200 [] "hello"))) $ \serverPort -> do
        request <- parseUrlThrow (concat ["http://127.0.0.1:", show serverPort, "/"])
        result <- runNoLoggingT (httpCall env request)
        case result of
          Right response -> responseBody response `shouldBe` "hello"
          Left err -> expectationFailure (show err)
