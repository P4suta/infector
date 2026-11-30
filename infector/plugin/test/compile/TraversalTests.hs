{-# LANGUAGE OverloadedStrings #-}

-- | The forms that the traversal reaches in this cycle, one site of the forms fixture per form.
module TraversalTests (traversalTests) where

import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import PluginSessions (assertOnlyManifest)
import SwitchBuilds (buildInstrumented, moduleManifest)
import SwitchPrograms (formSites, forms, mutantRecord)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

traversalTests :: Harness -> TestTree
traversalTests harness = testGroup "traversal" [manifestTest harness]

-- | The manifest of @Forms@ lists the mutant of each site with its span, its variant, its texts, and its declaration path.
manifestTest :: Harness -> TestTree
manifestTest harness =
    testCase "lists one mutant for each form that the traversal covers, with its declaration path" . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 forms ["Forms.hs"]
        mutants <- traverse mutantRecord formSites
        assertOnlyManifest workspace result "Forms" =<< moduleManifest workspace session forms "Forms" "Forms.hs" mutants []
