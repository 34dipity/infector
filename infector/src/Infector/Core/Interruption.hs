{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}

{- | The signals that interrupt a campaign, the record of the first one, and the answer of a request that waits for a process or a lock.
The interpreter records the first of these signals and answers every later wait with it, so the program decides what an interruption ends.
-}
module Infector.Core.Interruption (
    InterruptingSignal (..),
    signalName,
    signalNumber,
    MonotonicTime (..),
    RecordedSignal (..),
    Delivery (..),
    recordDelivery,
    Waited (..),
    waited,
) where

import Data.Kind (Type)
import Data.Text (Text)
import Data.Word (Word64)

-- | A signal that interrupts a campaign.
type InterruptingSignal :: Type
data InterruptingSignal
    = -- | @SIGHUP@, which a terminal sends when it closes.
      Hangup
    | -- | @SIGINT@, which a terminal sends for Ctrl-C.
      Interrupt
    | -- | @SIGQUIT@, which a terminal sends for Ctrl-\\.
      Quit
    | -- | @SIGTERM@, which a supervisor sends to end a process.
      Terminate
    deriving stock (Bounded, Enum, Eq, Ord, Show)

-- | The signal's name, such as @SIGINT@.
signalName :: InterruptingSignal -> Text
signalName signal = case signal of
    Hangup -> "SIGHUP"
    Interrupt -> "SIGINT"
    Quit -> "SIGQUIT"
    Terminate -> "SIGTERM"

{- | The signal's number, 1, 2, 3, or 15, which POSIX fixes on every system that supports its X/Open System Interfaces.
A shell reports a process that the signal ended with 128 plus this number.
-}
signalNumber :: InterruptingSignal -> Int
signalNumber signal = case signal of
    Hangup -> 1
    Interrupt -> 2
    Quit -> 3
    Terminate -> 15

-- | A reading of the monotonic clock in nanoseconds.
type MonotonicTime :: Type
newtype MonotonicTime = MonotonicTime Word64
    deriving stock (Eq, Ord, Show)

-- | The first interrupting signal that reached the process, with the reading of the monotonic clock when its handler ran.
type RecordedSignal :: Type
data RecordedSignal = RecordedSignal
    { recordedSignal :: InterruptingSignal
    , recordedAt :: MonotonicTime
    }
    deriving stock (Eq, Show)

-- | What an interrupting signal means for the process, given the record when its handler ran.
type Delivery :: Type
data Delivery
    = -- | The record was empty, so this signal interrupts the campaign.
      FirstSignal
    | {- | The signal came less than a second after the first one, and changes nothing.
      A terminal sends its signal to the whole foreground group, and a parent in that group may pass the signal on, so one key press can reach infector twice.
      -}
      SameInterruption
    | -- | The signal came a second or more after the first one, so the process ends at once.
      SecondSignal
    deriving stock (Eq, Show)

{- | The record after a signal whose handler ran at this reading of the clock, and what the signal means.
The record keeps the first signal and its reading.
Each signal's handler runs in a thread of its own, so a handler may read the clock before another handler's reading that the record already holds.
That signal belongs to the same interruption.
-}
recordDelivery :: MonotonicTime -> InterruptingSignal -> Maybe RecordedSignal -> (Maybe RecordedSignal, Delivery)
recordDelivery now@(MonotonicTime arrival) signal recorded = case recorded of
    Nothing -> (Just (RecordedSignal signal now), FirstSignal)
    Just (RecordedSignal _ (MonotonicTime first))
        | arrival < first || arrival - first < oneSecond -> (recorded, SameInterruption)
        | otherwise -> (recorded, SecondSignal)
  where
    oneSecond :: Word64
    oneSecond = 1000000000

{- | The answer of a request that waits for a process or for the project's lock.
A request answers 'InterruptedBy' with the recorded signal when the record held one before the request started or while it waited.
A request that started a process ends it before it answers so.
-}
type Waited :: Type -> Type

type role Waited representational
data Waited a
    = -- | A signal interrupted the wait, and the request has no answer of its own.
      InterruptedBy InterruptingSignal
    | -- | The request's own answer.
      Answered a
    deriving stock (Eq, Functor, Show)

-- | The value of an interrupted wait from its signal, or of an answered one from its answer.
waited :: (InterruptingSignal -> b) -> (a -> b) -> Waited a -> b
waited interrupted answered wait = case wait of
    InterruptedBy signal -> interrupted signal
    Answered answer -> answered answer
