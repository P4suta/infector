{- | Neutrality: without any variable, the instrumented executable prints exactly what the executable built without the plugin prints.
Each test pairs that comparison with the activation of one mutant of the same build, so a plugin that switches nothing fails it.
-}
module NeutralityTests (neutralityTests) where

import Harness.Session (Harness, Optimisation)
import Harness.Workspace (withWorkspace)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildPlain, printing, runProgram)
import SwitchPrograms (
    Program (programDirectory),
    Site (siteOccurrence, siteVariant),
    activation,
    activationSites,
    activeLines,
    formSites,
    forms,
    mutantIdFor,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

neutralityTests :: Harness -> TestTree
neutralityTests harness =
    testGroup
        "neutrality"
        [ neutralityTest harness program mutable site optimisation
        | (program, mutable, site : _) <- [(forms, ["Forms.hs"], formSites), (activation, ["Arithmetic.hs"], activationSites)]
        , optimisation <- [minBound .. maxBound]
        ]

neutralityTest :: Harness -> Program -> [FilePath] -> Site -> Optimisation -> TestTree
neutralityTest harness program mutable site optimisation =
    testCase ("prints what the build without the plugin prints when no variable is set, for " <> programDirectory program <> " at " <> show optimisation)
        . withWorkspace
        $ \plainWorkspace -> withWorkspace $ \workspace -> do
            buildPlain harness plainWorkspace optimisation program
            _ <- buildInstrumented harness workspace optimisation program mutable
            plain <- runProgram plainWorkspace []
            instrumented <- runProgram workspace []
            instrumented @?= plain
            mutant <- mutantIdFor (siteVariant site) (siteOccurrence site)
            active <- runProgram workspace (activeEnvironment mutant)
            active @?= printing (activeLines program site)
