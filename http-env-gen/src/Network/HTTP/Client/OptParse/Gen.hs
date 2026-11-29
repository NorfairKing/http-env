{-# OPTIONS_GHC -fno-warn-orphans #-}

module Network.HTTP.Client.OptParse.Gen where

import Control.CircuitBreaker.Gen ()
import Control.FailureBudget.Gen ()
import Data.GenValidity
import Data.GenValidity.Time ()
import Network.HTTP.Client.OptParse
import Network.HTTP.Client.RateLimit.Gen ()
import Test.QuickCheck (oneof, suchThat)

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
      <*> optionalOf (genValid `suchThat` (>= 1))
      <*> optionalOf positiveDuration
      <*> optionalOf (genValid `suchThat` (>= 1))
      <*> optionalOf positiveDuration
      <*> genValid
    where
      optionalOf g = oneof [pure Nothing, Just <$> g]
      positiveDuration = (abs <$> genValid) `suchThat` (> 0)
