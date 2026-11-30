{-# OPTIONS_GHC -fno-warn-orphans #-}

module Network.HTTP.Env.RateLimit.Gen where

import Data.GenValidity
import Network.HTTP.Env.RateLimit

instance GenValid RateLimitHeaders where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
