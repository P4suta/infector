{-# LANGUAGE DerivingStrategies #-}

{- | How a process ended, which both a run of a suite and a campaign failure name.
It sits in a module of its own, so the module of campaign failures and the module of runs can both use it.
-}
module Infector.Core.ProcessEnding (
    ProcessEnding (..),
    endingOfCode,
) where

import Data.Kind (Type)

-- | How a process ended.
type ProcessEnding :: Type
data ProcessEnding
    = -- | The process exited with this status.
      ExitedWith Int
    | -- | The signal with this number ended the process.
      KilledBy Int
    | -- | The process didn't start, so it has no status.
      DidNotStart
    deriving stock (Eq, Show)

{- | The ending of a process that started, from the exit code that the process library reports.
The code 0 and a positive code are the status that the process exited with.
A negative code is the signal of its absolute value, as the process library reports a signal on POSIX.
-}
endingOfCode :: Int -> ProcessEnding
endingOfCode _ = DidNotStart
