{-# LANGUAGE DerivingStrategies #-}

{- | The two units in which a campaign measures time, and every conversion between them.
A deadline is a count of microseconds, and the monotonic clock counts nanoseconds.
-}
module Infector.Core.Duration (
    Microseconds (..),
    Nanoseconds (..),
    inNanoseconds,
    roundedUp,
    cappedMicroseconds,
) where

import Data.Kind (Type)
import Data.Ratio ((%))

-- | A suite's deadline, or the time of a run as the journal records it.
type Microseconds :: Type
newtype Microseconds = Microseconds {microsecondsCount :: Int}
    deriving newtype (Bounded, Eq, Num, Ord, Show)

-- | A reading of the monotonic clock, or the time between two readings.
type Nanoseconds :: Type
newtype Nanoseconds = Nanoseconds {nanosecondsCount :: Integer}
    deriving newtype (Eq, Num, Ord, Show)

-- | The same time in nanoseconds.
inNanoseconds :: Microseconds -> Nanoseconds
inNanoseconds (Microseconds count) = Nanoseconds (1000 * toInteger count)

{- | This factor times the time, rounded up to a whole microsecond.
A negative product gives zero, and the largest 'Microseconds' caps the result.
-}
roundedUp :: Rational -> Nanoseconds -> Microseconds
roundedUp factor (Nanoseconds count) = cappedMicroseconds (ceiling (factor * (count % 1000)))

-- | This count of microseconds, held between zero and the largest 'Microseconds'.
cappedMicroseconds :: Integer -> Microseconds
cappedMicroseconds count = Microseconds (fromInteger (max 0 (min (toInteger (maxBound :: Int)) count)))
