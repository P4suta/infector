{-# LANGUAGE OverloadedStrings #-}

{- | Activation of each mutant of the activation fixture at @-O0@ and @-O1@.
The fixture's other module inlines one mutated function at @-O1@, calls a function with a @Num@ constraint at two types, and holds two sites in one function.
-}
module ActivationTests (activationTests) where

import Data.Foldable (for_)
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import PluginSessions (assertOnlyManifest)
import SwitchBuilds (activeEnvironment, buildInstrumented, moduleManifest, printing, runProgram)
import SwitchPrograms (
    Program (programBaseline),
    Site (siteDescription, siteOccurrence, siteVariant),
    activation,
    activationSites,
    activeLines,
    mutantIdFor,
    mutantRecord,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

activationTests :: Harness -> TestTree
activationTests harness =
    testGroup
        "activation"
        ( [manifestTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [siteTest harness optimisation site | optimisation <- [minBound .. maxBound], site <- activationSites]
            <> [inertValueTest harness "an id that no mutant has" "0123456789abcdef", inertValueTest harness "an empty value" ""]
        )

-- | The manifest of @Arithmetic@ lists its six mutants, the same at both optimisation levels.
manifestTest :: Harness -> Optimisation -> TestTree
manifestTest harness optimisation =
    testCase ("lists the six mutants of the activation fixture at " <> show optimisation) . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace optimisation activation ["Arithmetic.hs"]
        mutants <- traverse mutantRecord activationSites
        assertOnlyManifest workspace result "Arithmetic" =<< moduleManifest workspace session activation "Arithmetic" "Arithmetic.hs" mutants []

{- | The executable with the site's id in @INFECTOR_ACTIVE@ prints the lines that the site decides with the other operator and every other line unchanged.
The site under the @Num@ constraint decides two lines, its uses at @Int@ and at @Double@.
-}
siteTest :: Harness -> Optimisation -> Site -> TestTree
siteTest harness optimisation site =
    testCase ("switches " <> siteDescription site <> " alone at " <> show optimisation) . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace optimisation activation ["Arithmetic.hs"]
        mutant <- mutantIdFor (siteVariant site) (siteOccurrence site)
        run <- runProgram workspace (activeEnvironment mutant)
        run @?= printing (activeLines activation site)

{- | The executable with this value in @INFECTOR_ACTIVE@ prints its baseline, and the same executable with a mutant's id switches that mutant's site.
The test first makes sure that the value is no mutant's id.
-}
inertValueTest :: Harness -> String -> String -> TestTree
inertValueTest harness description value =
    testCase ("changes nothing for " <> description <> " in INFECTOR_ACTIVE, while a mutant's id switches its site") . withWorkspace $ \workspace -> do
        ids <- traverse (\site -> mutantIdFor (siteVariant site) (siteOccurrence site)) activationSites
        assertBool ("the test's value is the id of a mutant: " <> value) (value `notElem` ids)
        _ <- buildInstrumented harness workspace O0 activation ["Arithmetic.hs"]
        inert <- runProgram workspace (activeEnvironment value)
        inert @?= printing (programBaseline activation)
        for_ (zip activationSites ids) $ \(site, mutant) -> do
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines activation site)
