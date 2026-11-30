{-# LANGUAGE OverloadedStrings #-}

{- | Activation of each mutant of the activation fixture at @-O0@ and @-O1@.
The fixture's other module inlines one mutated function at @-O1@, calls a function with a @Num@ constraint at two types, and holds two sites in one function.
-}
module ActivationTests (activationTests) where

import Harness.Session (Harness, Optimisation)
import Harness.Workspace (withWorkspace)
import PluginSessions (assertOnlyManifest)
import SwitchBuilds (buildInstrumented, moduleManifest)
import SwitchPrograms (activation, activationSites, mutantRecord)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

activationTests :: Harness -> TestTree
activationTests harness = testGroup "activation" [manifestTest harness optimisation | optimisation <- [minBound .. maxBound]]

-- | The manifest of @Arithmetic@ lists its six mutants, the same at both optimisation levels.
manifestTest :: Harness -> Optimisation -> TestTree
manifestTest harness optimisation =
    testCase ("lists the six mutants of the activation fixture at " <> show optimisation) . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace optimisation activation ["Arithmetic.hs"]
        mutants <- traverse mutantRecord activationSites
        assertOnlyManifest workspace result "Arithmetic" =<< moduleManifest workspace session activation "Arithmetic" "Arithmetic.hs" mutants []
