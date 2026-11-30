{-# LANGUAGE OverloadedStrings #-}

{- | The forms outside the traversal of this cycle: an instance method, a pattern binding, a list element, and a statement of a @do@ block.
A plus sign in such a form appears nowhere in the manifest, neither as a mutant nor as a rejected candidate nor in a skipped region.
-}
module UncoveredTests (uncoveredTests) where

import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import PluginSessions (assertOnlyManifest)
import SwitchBuilds (buildInstrumented, moduleManifest)
import SwitchPrograms (mutantRecord, uncovered, uncoveredSite)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

uncoveredTests :: Harness -> TestTree
uncoveredTests harness = testGroup "uncovered forms" [manifestTest harness]

-- | The manifest of @Uncovered@ lists its accepted site alone, and it lists no rejected candidate or skipped region.
manifestTest :: Harness -> TestTree
manifestTest harness =
    testCase "lists the accepted plus sign alone and nothing for the plus signs in forms outside the traversal" . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 uncovered ["Uncovered.hs"]
        mutant <- mutantRecord uncoveredSite
        assertOnlyManifest workspace result "Uncovered" =<< moduleManifest workspace session uncovered "Uncovered" "Uncovered.hs" [mutant] []
