{-# LANGUAGE OverloadedStrings #-}

-- | The forms that the traversal reaches in this cycle, one site of the forms fixture per form.
module TraversalTests (traversalTests) where

import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import PluginSessions (assertOnlyManifest)
import SwitchBuilds (activeEnvironment, buildInstrumented, moduleManifest, printing, runProgram)
import SwitchPrograms (
    Site (siteDescription, siteOccurrence, siteVariant),
    activeLines,
    formBoundaries,
    formGuardRefusal,
    formSites,
    forms,
    mutantIdFor,
    mutantRecord,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

traversalTests :: Harness -> TestTree
traversalTests harness = testGroup "traversal" (manifestTest harness : map (activationTest harness) formSites)

-- | The manifest of @Forms@ lists the mutant of each site with its span, its variant, its texts, and its declaration path.
manifestTest :: Harness -> TestTree
manifestTest harness =
    testCase "lists one mutant for each form that the traversal covers, with its declaration path" . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 forms ["Forms.hs"]
        mutants <- traverse mutantRecord (formSites <> formBoundaries)
        refused <- formGuardRefusal
        assertOnlyManifest workspace result "Forms" =<< moduleManifest workspace session forms "Forms" "Forms.hs" mutants [refused]

-- | The executable with the site's id in @INFECTOR_ACTIVE@ prints the site's own line with the other operator and every other line unchanged.
activationTest :: Harness -> Site -> TestTree
activationTest harness site =
    testCase ("switches the operator in " <> siteDescription site <> " and changes its line alone") . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace O0 forms ["Forms.hs"]
        mutant <- mutantIdFor (siteVariant site) (siteOccurrence site)
        run <- runProgram workspace (activeEnvironment mutant)
        run @?= printing (activeLines forms site)
