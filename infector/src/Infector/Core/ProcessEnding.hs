{-# LANGUAGE DerivingStrategies #-}

{- | How a process ended, which both a run of a suite and a campaign failure name.
It sits in a module of its own, so the module of campaign failures and the module of runs can both use it.
A process that didn't start has no ending, so a request that starts a process answers an optional ending.
-}
module Infector.Core.ProcessEnding (
    ProcessEnding (..),
    endingOfCode,
    interruptingSignalOf,
) where

import Data.Kind (Type)
import Data.List (find)
import Infector.Core.Interruption (InterruptingSignal, signalNumber)

-- | How a process that started ended.
type ProcessEnding :: Type
data ProcessEnding
    = -- | The process exited with this status.
      ExitedWith Int
    | -- | The signal with this number ended the process.
      KilledBy Int
    deriving stock (Eq, Show)

{- | The ending of a process that started, from the exit code that the process library reports.
A code of 0 or more is the status that the process exited with.
A negative code is the signal of its absolute value, as the process library reports a signal on POSIX.
-}
endingOfCode :: Int -> ProcessEnding
endingOfCode code
    | code < 0 = KilledBy (negate code)
    | otherwise = ExitedWith code

-- | The interrupting signal that ended the process, by the number that POSIX gives each, or nothing for any other ending.
interruptingSignalOf :: ProcessEnding -> Maybe InterruptingSignal
interruptingSignalOf ending = case ending of
    KilledBy number -> find ((== number) . signalNumber) [minBound .. maxBound]
    ExitedWith _ -> Nothing
