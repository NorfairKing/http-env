{-# OPTIONS_GHC -fno-warn-orphans #-}

module Network.HTTP.Client.RateLimit.Gen where

import Data.GenValidity
import Network.HTTP.Client.RateLimit

instance GenValid RateLimitHeaders where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
