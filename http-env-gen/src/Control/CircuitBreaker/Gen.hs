{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Control.CircuitBreaker.Gen where

import Control.CircuitBreaker
import Control.CircuitBreaker.Retry (Attempts (..))
import Data.GenValidity
import Data.GenValidity.Time ()
import Test.QuickCheck (suchThat)

instance GenValid Outcome where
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
  -- The threshold must be >= 1 and the reset timeout > 0 to be valid. We
  -- reject a zero threshold rather than '(+ 1)' it: 'genValid @Word' produces
  -- 'maxBound' with meaningful frequency, and 'maxBound + 1' wraps to 0, which
  -- would generate an invalid value. The rejected value (exactly 0) is a
  -- vanishingly small fraction of the 'Word' range, so this still produces the
  -- extreme thresholds the generator is meant to cover.
  genValid = do
    circuitBreakerSettingsFailureThreshold <- genValid `suchThat` (>= 1)
    circuitBreakerSettingsResetTimeout <- (abs <$> genValid) `suchThat` (> 0)
    pure CircuitBreakerSettings {..}

-- shrinkValidStructurally shrinks the fields and already keeps only valid
-- results (threshold >= 1, reset timeout > 0).

instance GenValid Attempts where
  -- Zero is rejected rather than added to, for the reason given for the
  -- threshold above.
  genValid = Attempts <$> genValid `suchThat` (>= 1)
