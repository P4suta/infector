{- | The mutant phase as a state machine that asks for one run at a time and decides every mutant's status itself.
The adapter only makes the run that a step asks for and gives back that run's observation.
It never builds the input of @classifyMutant@ and never chooses a suite.
It can't reach the end past a run that it skipped, since the only way forward is the observation of the run that the step asked for.
It can still feed a false observation, which no type can prevent.
-}
module Infector.Core.MutantPhase (
    MutantPhase (..),
    startMutantPhase,
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Infector.Core.Result (Classification (Decided, Undecided), MutantStatus, RunObservation, classifyMutant)
import Infector.Protocol.MutantIdentity (MutantId)

{- | One step of the mutant phase.
It has no 'Show' instance, since a step that asks for a run holds the continuation.
-}
type MutantPhase :: Type
data MutantPhase
    = -- | Make the run of this mutant in the suite with this id, and give its observation to the continuation, which gives the next step.
      RunNext MutantId Text (RunObservation -> MutantPhase)
    | -- | The phase ended with every mutant's status.
      PhaseComplete (Map MutantId MutantStatus)

{- | The first step of the mutant phase, given the campaign's mutants in the order in which they run, each with its reaching suites from the baseline.

The phase runs the mutants in the given order, and each mutant in its reaching suites in the ascending order of their ids.
After each run, @classifyMutant@ of the mutant's reach with the observations made so far decides whether the mutant leaves the phase.
A mutant leaves the phase once that classification decides it, so a killing run ends the mutant's remaining runs.
A mutant without a reaching suite leaves the phase as @not-reached@ without a run.
The phase asks for no pair of a mutant and a suite twice and for no run of a suite outside a mutant's reach.
A mutant id that appears again later in the input counts only at its first place.
The end holds every mutant of the input with its status.
-}
startMutantPhase :: [(MutantId, Set Text)] -> MutantPhase
startMutantPhase reach = nextMutant reach Map.empty
  where
    -- The step for the remaining mutants, given the statuses decided so far, which skips a mutant that already has one.
    nextMutant :: [(MutantId, Set Text)] -> Map MutantId MutantStatus -> MutantPhase
    nextMutant remaining statuses = case remaining of
        [] -> PhaseComplete statuses
        (mutant, suites) : rest
            | Map.member mutant statuses -> nextMutant rest statuses
            | otherwise -> nextRun mutant suites Map.empty rest statuses

    -- The step for one mutant with the observations made so far, which the classification alone decides.
    nextRun :: MutantId -> Set Text -> Map Text RunObservation -> [(MutantId, Set Text)] -> Map MutantId MutantStatus -> MutantPhase
    nextRun mutant suites made rest statuses = case classifyMutant (Map.union (Just <$> made) (Map.fromSet (const Nothing) suites)) of
        Decided status -> nextMutant rest (Map.insert mutant status statuses)
        Undecided (suite :| _) -> RunNext mutant suite (\observation -> nextRun mutant suites (Map.insert suite observation made) rest statuses)
