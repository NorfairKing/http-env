{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Control.FailureBudget.Gen where

import Control.CircuitBreaker.Numeric (intToWord, wordToInt)
import Control.FailureBudget
import Data.GenValidity
import Data.GenValidity.Containers ()
import Data.GenValidity.Time ()
import qualified Data.Sequence as Seq
import Test.QuickCheck (suchThat)

instance GenValid FailureBudgetSettings where
  -- Zero is rejected rather than added to: 'genValid @Word' produces
  -- 'maxBound' often enough that adding one would wrap it to zero.
  genValid = do
    failureBudgetSettingsFailures <- genValid `suchThat` (>= 1)
    failureBudgetSettingsWindow <- (abs <$> genValid) `suchThat` (> 0)
    pure FailureBudgetSettings {..}

instance GenValid FailureBudget where
  genValid = do
    failureBudgetLimit <- genValid `suchThat` (\limit -> limit >= 1 && limit <= intToWord maxBound)
    failureBudgetWindowNanos <- genValid
    failureBudgetFailures <- Seq.take (wordToInt failureBudgetLimit) <$> genValid
    pure FailureBudget {..}

instance GenValid FailureBudgetStatus where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid FailureBudgetReport where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
