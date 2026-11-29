{-# OPTIONS_GHC -fno-warn-orphans #-}

module Network.HTTP.Client.OptParse.Gen where

import Control.CircuitBreaker.Gen ()
import Control.FailureBudget.Gen ()
import Data.GenValidity
import Data.GenValidity.Time ()
import Data.Time (NominalDiffTime)
import Network.HTTP.Client.OptParse
import Network.HTTP.Client.RateLimit.Gen ()
import Test.QuickCheck (Gen, oneof, suchThat)

instance GenValid Backoff where
  genValid = BackoffFullJitter <$> ((abs <$> genValid) `suchThat` (> 0))

instance GenValid HttpEnvSettings where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid HttpEnvOverrides where
  genValid =
    HttpEnvOverrides
      <$> genValid
      <*> optionalOf positiveDuration
      <*> genValid
      <*> genValid
      <*> genValid

instance GenValid CircuitBreakerOverrides where
  genValid =
    CircuitBreakerOverrides
      <$> optionalOf (genValid `suchThat` (>= 1))
      <*> optionalOf positiveDuration

instance GenValid FailureBudgetOverrides where
  genValid =
    FailureBudgetOverrides
      <$> optionalOf (genValid `suchThat` (>= 1))
      <*> optionalOf positiveDuration

optionalOf :: Gen a -> Gen (Maybe a)
optionalOf g = oneof [pure Nothing, Just <$> g]

positiveDuration :: Gen NominalDiffTime
positiveDuration = (abs <$> genValid) `suchThat` (> 0)
