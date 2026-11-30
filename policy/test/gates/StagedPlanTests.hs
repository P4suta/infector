{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module StagedPlanTests (stagedPlanTests) where

import Data.Foldable (toList)
import Data.Kind (Type)
import Data.Text (Text)
import Infector.Policy.Gate (
    Discovery (Absent, Present),
    Gate (gateDefaultTargets, gateName),
    GateName (gateNameText),
    Target (Target, targetPath),
 )
import Infector.Policy.Gates (formatCabal, formatHaskell, warnings, workflowSyntax)
import Infector.Policy.Staged (
    StagedCheck (CheckCovered, SkipUncovered),
    StagedPlan (NothingToCheck, StagedChecks),
    planStaged,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

stagedPlanTests :: TestTree
stagedPlanTests =
    testGroup
        "planStaged"
        [ testCase "runs each gate over the staged files that it covers below its default targets" $
            summarise (planStaged [formatHaskell, formatCabal, workflowSyntax] (map staged [gateSource, packageDescription, checkWorkflow]))
                @?= Steps [Checks "format-haskell" [gateSource], Checks "format-cabal" [packageDescription], Checks "workflow-syntax" [checkWorkflow]]
        , testCase "keeps the staged order of the files that one gate checks" $
            summarise (planStaged [formatHaskell] (map staged [runSource, packageDescription, gateSource]))
                @?= Steps [Checks "format-haskell" [runSource, gateSource]]
        , testCase "follows the order of the gate list" $
            summarise (planStaged [workflowSyntax, formatHaskell] (map staged [gateSource, checkWorkflow]))
                @?= Steps [Checks "workflow-syntax" [checkWorkflow], Checks "format-haskell" [gateSource]]
        , testCase "runs no gate over a file outside the gate's default targets" $
            summarise (planStaged [workflowSyntax, formatHaskell] (map staged [corePurityRules, gateSource]))
                @?= Steps [Skips "workflow-syntax", Checks "format-haskell" [gateSource]]
        , testCase "marks a gate without a covered staged file as skipped" $
            summarise (planStaged [formatHaskell, formatCabal] [staged gateSource])
                @?= Steps [Checks "format-haskell" [gateSource], Skips "format-cabal"]
        , testCase "exempts files below a fixture root even when a gate's targets hold them" $
            summarise (planStaged [policyWideFormat] (map staged [formatFixture, gateSource]))
                @?= Steps [Checks "format-haskell" [gateSource]]
        , testCase "exempts no file outside a fixture root whose path starts with the same characters" $
            summarise (planStaged [policyWideFormat] [staged fixtureNeighbour])
                @?= Steps [Checks "format-haskell" [fixtureNeighbour]]
        , testCase "ignores staged files reported absent" $
            summarise (planStaged [formatHaskell, formatCabal] [removed removedSource, staged packageDescription])
                @?= Steps [Skips "format-haskell", Checks "format-cabal" [packageDescription]]
        , testCase "never runs or lists the warnings gate, even with a staged project file" $
            summarise (planStaged [warnings, formatHaskell] (map staged [projectFile, gateSource]))
                @?= Steps [Checks "format-haskell" [gateSource]]
        , testCase "leaves nothing to check when every staged file is exempt, absent, or outside every gate that runs" $
            summarise
                ( planStaged
                    [policyWideFormat, formatCabal, warnings]
                    [staged formatFixture, removed removedSource, staged projectFile, staged readme]
                )
                @?= NothingToCheckSummary
        ]

-- | A plan with each gate replaced by its name, because a gate has no equality.
type PlanSummary :: Type
data PlanSummary
    = NothingToCheckSummary
    | Steps [StepSummary]
    deriving stock (Eq, Show)

type StepSummary :: Type
data StepSummary
    = Checks Text [FilePath]
    | Skips Text
    deriving stock (Eq, Show)

summarise :: StagedPlan -> PlanSummary
summarise NothingToCheck = NothingToCheckSummary
summarise (StagedChecks steps) = Steps (map summariseStep (toList steps))
  where
    summariseStep :: StagedCheck -> StepSummary
    summariseStep (CheckCovered gate targets) = Checks (gateNameText (gateName gate)) (map targetPath (toList targets))
    summariseStep (SkipUncovered skipped) = Skips (gateNameText skipped)

-- | What the adapter reports for a staged path that exists as a file.
staged :: FilePath -> Discovery
staged path = Present (Target path) [path]

-- | What the adapter reports for a staged path that no longer exists.
removed :: FilePath -> Discovery
removed = Absent . Target

-- | The Haskell format gate with a default target that holds the fixture root.
policyWideFormat :: Gate
policyWideFormat = formatHaskell{gateDefaultTargets = [Target "policy"]}

gateSource :: FilePath
gateSource = "policy/src/Infector/Policy/Gate.hs"

runSource :: FilePath
runSource = "policy/src/Infector/Policy/Run.hs"

removedSource :: FilePath
removedSource = "policy/src/Infector/Policy/Removed.hs"

packageDescription :: FilePath
packageDescription = "policy/infector-policy.cabal"

checkWorkflow :: FilePath
checkWorkflow = ".github/workflows/check.yml"

corePurityRules :: FilePath
corePurityRules = "policy/core-purity.yaml"

formatFixture :: FilePath
formatFixture = "policy/fixtures/format-haskell/rejected/irregular-spacing/Scoreboard.hs"

fixtureNeighbour :: FilePath
fixtureNeighbour = "policy/fixtures-extra/Main.hs"

projectFile :: FilePath
projectFile = "cabal.project"

readme :: FilePath
readme = "README.md"
