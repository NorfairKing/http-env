{-# LANGUAGE NumericUnderscores #-}

-- | Monomorphic numeric conversions.
-- Assumes a 64-bit platform, where an 'Int' holds every 'Word' and 'Int64'.
module Network.HTTP.Env.Numeric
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

-- | Assumes a 64-bit platform.
wordToInt :: Word -> Int
wordToInt = fromIntegral

-- | Wraps a negative 'Int'.
intToWord :: Int -> Word
intToWord = fromIntegral

-- | Assumes a 64-bit platform.
int64ToInt :: Int64 -> Int
int64ToInt = fromIntegral

-- | A whole number of seconds.
intToNominalDiffTime :: Int -> NominalDiffTime
intToNominalDiffTime = fromIntegral

-- | Seconds, as a 'Double'.
nominalDiffTimeToDouble :: NominalDiffTime -> Double
nominalDiffTimeToDouble = realToFrac

-- | A whole number of nanoseconds, as a duration.
nanosToNominalDiffTime :: Word64 -> NominalDiffTime
nanosToNominalDiffTime nanos = fromIntegral nanos / 1_000_000_000

-- | Seconds, as a 'Rational'.
rationalToNominalDiffTime :: Rational -> NominalDiffTime
rationalToNominalDiffTime = fromRational

-- | Exactly.
scientificToRational :: Scientific -> Rational
scientificToRational = toRational
