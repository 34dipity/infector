{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}

{- | The signals that interrupt a campaign, and the answer of a request that waits for a process or a lock.
The interpreter records the first of these signals and answers every later wait with it, so the program decides what an interruption ends.
-}
module Infector.Core.Interruption (
    InterruptingSignal (..),
    signalName,
    signalNumber,
    Waited (..),
    waited,
) where

import Data.Kind (Type)
import Data.Text (Text)

-- | A signal that interrupts a campaign.
type InterruptingSignal :: Type
data InterruptingSignal
    = -- | @SIGHUP@, which a terminal sends when it closes.
      Hangup
    | -- | @SIGINT@, which a terminal sends for Ctrl-C.
      Interrupt
    | -- | @SIGTERM@, which a supervisor sends to end a process.
      Terminate
    deriving stock (Bounded, Enum, Eq, Ord, Show)

-- | The signal's name, such as @SIGINT@.
signalName :: InterruptingSignal -> Text
signalName signal = case signal of
    Hangup -> "SIGHUP"
    Interrupt -> "SIGINT"
    Terminate -> "SIGTERM"

{- | The signal's number, 1, 2, or 15, which POSIX fixes on every system that supports its X/Open System Interfaces.
A shell reports a process that the signal ended with 128 plus this number.
-}
signalNumber :: InterruptingSignal -> Int
signalNumber signal = case signal of
    Hangup -> 1
    Interrupt -> 2
    Terminate -> 15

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
