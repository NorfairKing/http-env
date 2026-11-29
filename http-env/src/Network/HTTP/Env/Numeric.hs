{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Monomorphic numeric conversions.
-- Assumes a 64-bit platform, where an 'Int' holds every 'Word' and 'Int64'.
module Network.HTTP.Env.Numeric
  ( wordToInt,
    wordToIntSaturating,
    integerToCount,
    intToWord,
    int64ToInt,
    intToNominalDiffTime,
    nanosToNominalDiffTime,
    nominalDiffTimeToNanos,
    nominalDiffTimeToMicros,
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

-- | Held at the largest 'Int'.
wordToIntSaturating :: Word -> Int
wordToIntSaturating w = fromIntegral (min w (fromIntegral (maxBound :: Int)))

-- | A count no larger than an 'Int' can hold, so that it can be used as one.
integerToCount :: Integer -> Maybe Word
integerToCount n =
  if n >= 0 && n <= toInteger (maxBound :: Int)
    then Just (fromInteger n)
    else Nothing

-- | Wraps a negative 'Int'.
intToWord :: Int -> Word
intToWord = fromIntegral

-- | Assumes a 64-bit platform.
int64ToInt :: Int64 -> Int
int64ToInt = fromIntegral

-- | A whole number of seconds.
intToNominalDiffTime :: Int -> NominalDiffTime
intToNominalDiffTime = fromIntegral

-- | A whole number of nanoseconds, as a duration.
nanosToNominalDiffTime :: Word64 -> NominalDiffTime
nanosToNominalDiffTime nanos = fromIntegral nanos / 1_000_000_000

-- | Rounded to the nearest nanosecond, and held between zero and 'maxBound'.
nominalDiffTimeToNanos :: NominalDiffTime -> Word64
nominalDiffTimeToNanos = saturatingRound 1_000_000_000

-- | Rounded to the nearest microsecond, and held between zero and 'maxBound'.
nominalDiffTimeToMicros :: NominalDiffTime -> Int
nominalDiffTimeToMicros = saturatingRound 1_000_000

saturatingRound :: forall a. (Bounded a, Integral a) => Rational -> NominalDiffTime -> a
saturatingRound perSecond d =
  let rounded :: Integer
      rounded = round (toRational d * perSecond)
   in fromInteger (max 0 (min (toInteger (maxBound :: a)) rounded))

-- | Seconds, as a 'Rational'.
rationalToNominalDiffTime :: Rational -> NominalDiffTime
rationalToNominalDiffTime = fromRational

-- | Exactly.
scientificToRational :: Scientific -> Rational
scientificToRational = toRational
