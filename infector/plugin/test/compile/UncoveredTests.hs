{-# LANGUAGE OverloadedStrings #-}

{- | The forms outside the traversal of this cycle: an instance method, a pattern binding, a list element, and a statement of a @do@ block.
They continue with a pattern guard, a @let@ guard, and the builder of a pattern synonym, whose binding has a derived name.
A plus sign in such a form appears nowhere in the manifest, neither as a mutant nor as a rejected candidate nor in a skipped region.
-}
module UncoveredTests (uncoveredTests) where

import Data.Foldable (for_)
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import PluginSessions (assertOnlyManifests)
import SwitchBuilds (activeEnvironment, buildInstrumented, moduleManifest, printing, runProgram)
import SwitchPrograms (
    Program (programBaseline),
    Site (siteOccurrence, siteVariant),
    Variant (PlusToMinus),
    activeLines,
    mutantIdFor,
    mutantRecord,
    uncovered,
    uncoveredBoundary,
    uncoveredPluses,
    uncoveredSite,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

uncoveredTests :: Harness -> TestTree
uncoveredTests harness = testGroup "uncovered forms" (manifestTest harness : [behaviourTest harness optimisation | optimisation <- [minBound .. maxBound]])

-- | The files of the program that every session of these tests makes mutable.
mutableFiles :: [FilePath]
mutableFiles = ["Synonym.hs", "Uncovered.hs"]

{- | A run without a variable prints the baseline, and so does a run with each id that a plus sign outside the traversal would have as a mutant.
A run with the accepted site's id then changes that site's line alone.
-}
behaviourTest :: Harness -> Optimisation -> TestTree
behaviourTest harness optimisation =
    testCase ("never switches a plus sign outside the traversal, while the accepted one switches when active, at " <> show optimisation) . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace optimisation uncovered mutableFiles
        plain <- runProgram workspace []
        plain @?= printing (programBaseline uncovered)
        for_ uncoveredPluses $ \(form, occurrence) -> do
            mutant <- mutantIdFor PlusToMinus occurrence
            run <- runProgram workspace (activeEnvironment mutant)
            assertEqual ("the run with the id of the plus sign in " <> form) (printing (programBaseline uncovered)) run
        mutant <- mutantIdFor (siteVariant uncoveredSite) (siteOccurrence uncoveredSite)
        active <- runProgram workspace (activeEnvironment mutant)
        active @?= printing (activeLines uncovered uncoveredSite)

{- | The manifest of @Uncovered@ lists its accepted site alone, and the manifest of @Synonym@ lists no mutant.
Neither lists a rejected candidate or a skipped region.
-}
manifestTest :: Harness -> TestTree
manifestTest harness =
    testCase "lists the accepted plus sign alone and nothing for the plus signs in forms outside the traversal" . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 uncovered mutableFiles
        mutants <- traverse mutantRecord [uncoveredSite, uncoveredBoundary]
        synonym <- moduleManifest workspace session uncovered "Synonym" "Synonym.hs" [] []
        accepted <- moduleManifest workspace session uncovered "Uncovered" "Uncovered.hs" mutants []
        assertOnlyManifests workspace result [("Synonym", synonym), ("Uncovered", accepted)]
