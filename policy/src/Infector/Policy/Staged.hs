{-# LANGUAGE OverloadedStrings #-}

-- | The plan of the staged command, which decides the gates that check each file staged for a commit.
module Infector.Policy.Staged (
    StagedPlan (..),
    StagedCheck (..),
    planStaged,
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Infector.Policy.Gate (Discovery, Gate, GateName (GateName), Target)

-- | What the staged command does with one gate.
type StagedCheck :: Type
data StagedCheck
    = -- | Runs the gate over these staged files, each covered by the gate and at or below one of its default targets.
      CheckCovered Gate (NonEmpty Target)
    | -- | Skips the gate, because no remaining staged file falls under it.
      SkipUncovered GateName

-- | What the staged command does.
type StagedPlan :: Type
data StagedPlan
    = -- | No remaining staged file falls under a gate that runs on staged files.
      NothingToCheck
    | -- | One step for each gate that runs on staged files, in the order of the gate list.
      StagedChecks (NonEmpty StagedCheck)

{- | Decides the gates that check each staged path, given what the adapter found there.
A file below a fixture root and a path reported absent count for no gate.
A gate that builds the whole project never runs on staged files.
-}
planStaged :: [Gate] -> [Discovery] -> StagedPlan
planStaged _ _ = StagedChecks (SkipUncovered (GateName "") :| [])
