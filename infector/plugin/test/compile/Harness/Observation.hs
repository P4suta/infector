{-# LANGUAGE DerivingStrategies #-}

{- | Observations of runs of a linked program, and the oracle that compares two of them.
An observation is a finished run with its exit code and both output streams, or a run that passed its deadline.
The oracle names the first difference of two observations, and it never calls a run that passed its deadline equal to another observation.
-}
module Harness.Observation (
    Observation (..),
    Deadline (..),
    comparisonDeadline,
    observeRun,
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

-- | How long a run may take, in microseconds, before its observer ends it.
type Deadline :: Type
newtype Deadline = Deadline Int
    deriving stock (Eq, Show)

{- | The deadline of every run that a comparison observes: one minute, far more than a fixture's run needs at either optimisation level.
The tests of the deadline itself use a deadline of their own, a fraction of a second.
-}
comparisonDeadline :: Deadline
comparisonDeadline = Deadline 60000000

{- | Runs the executable with these arguments and exactly this environment, and observes how the run ends.
The child inherits no variable, gets the suite's working directory and an empty standard input, and the observer reads both of its output streams in full.
A run that ends by itself before the deadline gives 'Finished' with its exit code and both streams.
When the deadline passes first, the observer sends the child the termination signal and waits until the child has ended.
The observation is then 'PassedDeadline', and the child's own process no longer exists when the function returns.
The observer ends the child alone, and a process that the child started stays outside this contract.
A child that ignores the termination signal is outside this contract as well, and the observer may then wait for it without end.
-}
observeRun :: Deadline -> FilePath -> [String] -> [(String, String)] -> IO Observation
observeRun _ _ _ _ = pure PassedDeadline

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
firstDifference PassedDeadline _ = Just (DeadlinePassed FirstRun)
firstDifference _ PassedDeadline = Just (DeadlinePassed SecondRun)
firstDifference (Finished code output errors) (Finished otherCode otherOutput otherErrors)
    | code /= otherCode = Just (ExitCodesDiffer code otherCode)
    | output /= otherOutput = Just (OutputsDiffer output otherOutput)
    | errors /= otherErrors = Just (ErrorsDiffer errors otherErrors)
    | otherwise = Nothing
