{-# LANGUAGE NumericUnderscores #-}

-- | Monomorphic numeric conversions, so that a change to an inferred type
-- cannot silently change what a conversion does.
--
-- Assumes a 64-bit platform, where an 'Int' holds every 'Word' and every
-- 'Int64'.
module Control.CircuitBreaker.Numeric
  ( wordToInt,
    intToWord,
    int64ToInt,
    intToNominalDiffTime,
    nominalDiffTimeToDouble,
    nanosToNominalDiffTime,
    rationalToNominalDiffTime,
    scientificToRational,
  )
where

import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Time (NominalDiffTime)
import Data.Word (Word64)

wordToInt :: Word -> Int
wordToInt = fromIntegral

intToWord :: Int -> Word
intToWord = fromIntegral

int64ToInt :: Int64 -> Int
int64ToInt = fromIntegral

intToNominalDiffTime :: Int -> NominalDiffTime
intToNominalDiffTime = fromIntegral

nominalDiffTimeToDouble :: NominalDiffTime -> Double
nominalDiffTimeToDouble = realToFrac

-- | A whole number of nanoseconds, as a duration.
nanosToNominalDiffTime :: Word64 -> NominalDiffTime
nanosToNominalDiffTime nanos = fromIntegral nanos / 1_000_000_000

rationalToNominalDiffTime :: Rational -> NominalDiffTime
rationalToNominalDiffTime = fromRational

scientificToRational :: Scientific -> Rational
scientificToRational = toRational
