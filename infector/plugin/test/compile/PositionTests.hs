{- | Candidates out of their place switch nothing.
Each program compiles with every module mutable, at @-O0@ and @-O1@.
A run with the id that a moved or preprocessed candidate would have as a mutant prints the program's baseline.
A run with the id of an accepted site of the same build changes that site's lines, so a plugin that switches nothing fails each case.
-}
module PositionTests (positionTests) where

import Data.Foldable (for_)
import Harness.Session (Harness, Optimisation)
import Harness.Workspace (withWorkspace)
import SwitchBuilds (activeEnvironment, buildInstrumented, printing, runProgram, siteId)
import SwitchPrograms (
    Occurrence,
    Program (programBaseline, programDirectory, programModules),
    Site,
    Variant (PlusToMinus),
    activeLines,
    collision,
    earlySite,
    keptSite,
    movedPlus,
    mutantIdFor,
    preprocessed,
    preprocessedPluses,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

positionTests :: Harness -> TestTree
positionTests harness =
    testGroup
        "positions"
        [ behaviourTest harness program occurrences control optimisation
        | (program, occurrences, control) <- [(collision, [movedPlus], earlySite), (preprocessed, preprocessedPluses, keptSite)]
        , optimisation <- [minBound .. maxBound]
        ]

behaviourTest :: Harness -> Program -> [Occurrence] -> Site -> Optimisation -> TestTree
behaviourTest harness program occurrences control optimisation =
    testCase ("switches no candidate out of its place, while an accepted site switches, for " <> programDirectory program <> " at " <> show optimisation)
        . withWorkspace
        $ \workspace -> do
            _ <- buildInstrumented harness workspace optimisation program (programModules program)
            for_ occurrences $ \occurrence -> do
                mutant <- mutantIdFor PlusToMinus occurrence
                run <- runProgram workspace (activeEnvironment mutant)
                assertEqual ("the run with the id that the plus sign at " <> show occurrence <> " would have") (printing (programBaseline program)) run
            mutant <- siteId control
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines program control)
