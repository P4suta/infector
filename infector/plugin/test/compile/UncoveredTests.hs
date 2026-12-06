{-# LANGUAGE OverloadedStrings #-}

{- | The traversal skips the builder of a pattern synonym with a derived name.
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
    methodGuardRefusal,
    methodSites,
    mutantIdFor,
    mutantRecord,
    uncovered,
    uncoveredGuardRefusals,
    uncoveredModuleSites,
    uncoveredPluses,
    uncoveredSite,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

uncoveredTests :: Harness -> TestTree
uncoveredTests harness = testGroup "uncovered forms" (manifestTest harness : [behaviourTest harness optimisation | optimisation <- [minBound .. maxBound]])

-- | The files of the program that every session of these tests makes mutable.
mutableFiles :: [FilePath]
mutableFiles = ["MethodDispatch.hs", "Synonym.hs", "Uncovered.hs"]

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

{- | The method and expression fixtures list their accepted sites, and the manifest of @Synonym@ lists no mutant.
Neither lists a rejected candidate or a skipped region.
-}
manifestTest :: Harness -> TestTree
manifestTest harness =
    testCase "attributes written method bodies to their class or instance" . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 uncovered mutableFiles
        mutants <- traverse mutantRecord uncoveredModuleSites
        methods <- traverse mutantRecord methodSites
        refused <- sequence uncoveredGuardRefusals
        methodRefused <- methodGuardRefusal
        dispatch <- moduleManifest workspace session uncovered "MethodDispatch" "MethodDispatch.hs" methods [methodRefused]
        synonym <- moduleManifest workspace session uncovered "Synonym" "Synonym.hs" [] []
        accepted <- moduleManifest workspace session uncovered "Uncovered" "Uncovered.hs" mutants refused
        assertOnlyManifests workspace result [("MethodDispatch", dispatch), ("Synonym", synonym), ("Uncovered", accepted)]
