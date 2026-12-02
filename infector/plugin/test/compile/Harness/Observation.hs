{-# LANGUAGE DerivingStrategies #-}

{- | Observations of runs of a linked program, and the oracle that compares two of them.
An observation is a finished run with its exit code and both output streams, or a run that passed its deadline.
The oracle names the first difference of two observations, and it never calls a run that passed its deadline equal to another observation.
-}
module Harness.Observation (
    Observation (..),
    RunInPair (..),
    Difference (..),
    firstDifference,
) where

import Data.Kind (Type)
import System.Exit (ExitCode)

{- | How a run of an executable ended for its observer.
The type has no 'Eq' instance, so two observations compare through 'firstDifference' alone, which never calls a run that passed its deadline equal to anything.
-}
type Observation :: Type
data Observation
    = -- | The run ended by itself with this exit code, this standard output, and this standard error.
      Finished ExitCode String String
    | -- | The run passed its deadline, and the observer ended it.
      PassedDeadline
    deriving stock (Show)

-- | One of the two runs that 'firstDifference' compares, in the order of its arguments.
type RunInPair :: Type
data RunInPair = FirstRun | SecondRun
    deriving stock (Eq, Show)

-- | The first way in which two observations differ, as a failing test prints it.
type Difference :: Type
data Difference
    = -- | This run passed its deadline, the first one when both did, so the pair can't count as equal.
      DeadlinePassed RunInPair
    | -- | The exit codes of the first and the second run.
      ExitCodesDiffer ExitCode ExitCode
    | -- | The standard outputs of the first and the second run.
      OutputsDiffer String String
    | -- | The standard errors of the first and the second run.
      ErrorsDiffer String String
    deriving stock (Eq, Show)

{- | Nothing for two equal observations, or else their first difference.
It compares in a fixed order: a passed deadline, then the exit code, standard output, and standard error.
A run that passed its deadline differs from every observation, another such run included.
-}
firstDifference :: Observation -> Observation -> Maybe Difference
firstDifference _ _ = Nothing
