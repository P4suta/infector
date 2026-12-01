{-# LANGUAGE DerivingStrategies #-}

{- | How a process ended, which both a run of a suite and a campaign failure name.
It sits in a module of its own, so the module of campaign failures and the module of runs can both use it.
-}
module Infector.Core.ProcessEnding (ProcessEnding (..)) where

import Data.Kind (Type)

-- | How a process ended.
type ProcessEnding :: Type
data ProcessEnding
    = -- | The process exited with this status.
      ExitedWith Int
    | -- | The signal with this number ended the process.
      KilledBy Int
    deriving stock (Eq, Show)
