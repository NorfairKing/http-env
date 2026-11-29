{-# OPTIONS_GHC -fno-warn-orphans #-}

module Network.HTTP.Env.OptParse.Gen where

import Data.GenValidity
import Data.GenValidity.Time ()
import Data.Time (NominalDiffTime)
import Network.HTTP.Env.CircuitBreaker.Gen ()
import Network.HTTP.Env.FailureBudget.Gen ()
import Network.HTTP.Env.OptParse
import Network.HTTP.Env.RateLimit.Gen ()
import Test.QuickCheck (Gen, oneof, suchThat)

instance GenValid BackoffSettings where
  genValid = BackoffSettings <$> positiveDuration <*> positiveDuration <*> positiveDuration

instance GenValid BackoffOverrides where
  genValid =
    BackoffOverrides
      <$> optionalOf positiveDuration
      <*> optionalOf positiveDuration
      <*> optionalOf positiveDuration

instance GenValid HttpEnvSettings where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid HttpEnvOverrides where
  genValid =
    HttpEnvOverrides
      <$> genValid
      <*> genValid
      <*> genValid
      <*> genValid
      <*> genValid
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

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
