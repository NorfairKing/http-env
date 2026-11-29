{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Network.HTTP.Env.CircuitBreaker.Gen where

import Data.GenValidity
import Data.GenValidity.Time ()
import Network.HTTP.Env.CircuitBreaker
import Network.HTTP.Env.CircuitBreaker.Retry (Attempts (..))
import Test.QuickCheck (suchThat)

instance GenValid Outcome where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Admission where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid Decision where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid CircuitReport where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance (GenValid e) => GenValid (CircuitBreakerError e) where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid CircuitState where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid CircuitBreakerSettings where
  -- Zero is rejected rather than added to, because adding one wraps 'maxBound'.
  genValid = do
    circuitBreakerSettingsFailureThreshold <- genValid `suchThat` (>= 1)
    circuitBreakerSettingsResetTimeout <- (abs <$> genValid) `suchThat` (> 0)
    pure CircuitBreakerSettings {..}

instance GenValid Attempts where
  genValid = Attempts <$> genValid `suchThat` (>= 1)
