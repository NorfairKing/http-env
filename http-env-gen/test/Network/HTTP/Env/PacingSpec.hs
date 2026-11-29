{-# LANGUAGE ScopedTypeVariables #-}

module Network.HTTP.Env.PacingSpec (spec) where

import Control.Concurrent.TokenLimiter.Concurrent
  ( Count,
    TokenLimitConfig (..),
    TokenLimiter (..),
  )
import Network.HTTP.Env.Pacing
import Test.Syd
import Test.Syd.Validity
import UnliftIO.Async (replicateConcurrently)

spec :: Spec
spec = do
  describe "requestsPerHourConfig" $ do
    it "affords exactly the configured number of requests an hour" $
      forAllValid $ \(requestsPerHour :: Count) -> do
        tokenLimitConfigTokensPerSecond (requestsPerHourConfig requestsPerHour)
          `shouldBe` max 1 requestsPerHour
        requestTokenCost `shouldBe` 3600

    it "never builds a bucket that cannot refill" $
      tokenLimitConfigTokensPerSecond (requestsPerHourConfig 0)
        `shouldBe` 1

    it "starts full, so a quiet key can answer a burst at once" $
      forAllValid $ \(requestsPerHour :: Count) -> do
        let config = requestsPerHourConfig requestsPerHour
        tokenLimitConfigInitialTokens config
          `shouldBe` tokenLimitConfigMaxTokens config

    it "holds a burst of fifty requests" $
      forAllValid $ \(requestsPerHour :: Count) ->
        tokenLimitConfigMaxTokens (requestsPerHourConfig requestsPerHour)
          `shouldBe` 180000

  describe "keyedLimiter" $ do
    it "gives the same key the same limiter" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 4500
        first <- keyedLimiter limiters key
        second <- keyedLimiter limiters key
        (tokenLimiterLastServiced (requestLimiterTokenLimiter first) == tokenLimiterLastServiced (requestLimiterTokenLimiter second))
          `shouldBe` True

    it "gives different keys different limiters" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 4500
        first <- keyedLimiter limiters key
        second <- keyedLimiter limiters (key + 1)
        (tokenLimiterLastServiced (requestLimiterTokenLimiter first) == tokenLimiterLastServiced (requestLimiterTokenLimiter second))
          `shouldBe` False

    it "keeps every key's limiter as the others are used" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 4500
        one <- keyedLimiter limiters key
        other <- keyedLimiter limiters (key + 1)
        oneAgain <- keyedLimiter limiters key
        otherAgain <- keyedLimiter limiters (key + 1)
        (tokenLimiterLastServiced (requestLimiterTokenLimiter one) == tokenLimiterLastServiced (requestLimiterTokenLimiter oneAgain))
          `shouldBe` True
        (tokenLimiterLastServiced (requestLimiterTokenLimiter other) == tokenLimiterLastServiced (requestLimiterTokenLimiter otherAgain))
          `shouldBe` True

    it "gives concurrent callers on one key the same limiter" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 4500
        gotten <- replicateConcurrently 16 (keyedLimiter limiters key)
        case map (tokenLimiterLastServiced . requestLimiterTokenLimiter) gotten of
          [] -> expectationFailure "asked for no limiters"
          firstVar : rest -> all (== firstVar) rest `shouldBe` True

  describe "observeRequestsPerHour" $ do
    it "repaces a limiter that was already handed out" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 4500
        limiter <- keyedLimiter limiters key
        observeRequestsPerHour limiters key 9000
        tokenLimitConfigTokensPerSecond (tokenLimiterConfig (requestLimiterTokenLimiter limiter))
          `shouldBe` 9000
    it "paces a key at what the dependency says it is allowed" $
      forAllValid $ \(key :: Int) ->
        forAllValid $ \(generated :: Count) -> do
          let allowed = 1 + min generated 99999
          limiters <- newKeyedLimiters 4500
          observeRequestsPerHour limiters key allowed
          limiter <- keyedLimiter limiters key
          tokenLimitConfigTokensPerSecond (tokenLimiterConfig (requestLimiterTokenLimiter limiter))
            `shouldBe` allowed

    it "replaces the rate a key was already paced at" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 4500
        observeRequestsPerHour limiters key 9000
        observeRequestsPerHour limiters key 12500
        limiter <- keyedLimiter limiters key
        tokenLimitConfigTokensPerSecond (tokenLimiterConfig (requestLimiterTokenLimiter limiter))
          `shouldBe` 12500

    it "keeps the same bucket when the dependency reports the rate it is already using" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 4500
        observeRequestsPerHour limiters key 9000
        beforehand <- keyedLimiter limiters key
        observeRequestsPerHour limiters key 9000
        afterwards <- keyedLimiter limiters key
        (tokenLimiterLastServiced (requestLimiterTokenLimiter beforehand) == tokenLimiterLastServiced (requestLimiterTokenLimiter afterwards))
          `shouldBe` True

    it "takes the dependency's word for a key that has no limiter yet" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 9000
        observeRequestsPerHour limiters key 9000
        limiter <- keyedLimiter limiters key
        tokenLimitConfigTokensPerSecond (tokenLimiterConfig (requestLimiterTokenLimiter limiter))
          `shouldBe` 9000

    it "paces no key but the one the dependency answered about" $
      forAllValid $ \(key :: Int) -> do
        limiters <- newKeyedLimiters 4500
        observeRequestsPerHour limiters key 12500
        other <- keyedLimiter limiters (key + 1)
        tokenLimitConfigTokensPerSecond (tokenLimiterConfig (requestLimiterTokenLimiter other))
          `shouldBe` 4500
