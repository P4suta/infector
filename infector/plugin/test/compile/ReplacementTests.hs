{- | Candidates whose replacement would mean something else in the patched source switch nothing.
The replacement's spelling may resolve to no entity, to another entity, or to more than one entity, and a binding of the enclosing declaration may bind it.
Each program compiles with every module mutable, at @-O0@ and @-O1@.
A run with the id that such a candidate would have as a mutant prints the program's baseline.
A run with the id of an accepted site of the same build changes that site's lines, so a plugin that switches nothing fails each case.
-}
module ReplacementTests (replacementTests) where

import Data.Foldable (for_)
import Harness.Session (Harness, Optimisation)
import Harness.Workspace (withWorkspace)
import SwitchBuilds (activeEnvironment, buildInstrumented, printing, runProgram, siteId)
import SwitchPrograms (
    Occurrence,
    Program (programBaseline, programDirectory, programModules),
    Site,
    Variant (MinusToPlus, PlusToMinus),
    activeLines,
    hiddenPlusMinus,
    listedSite,
    mutantIdFor,
    mutualPlus,
    negation,
    negationPluses,
    nestedPlus,
    orderPluses,
    outOfScopePluses,
    plusArgumentMinus,
    scope,
    shadowedPluses,
    shadowing,
    spacedSite,
    untouchedSite,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

replacementTests :: Harness -> TestTree
replacementTests harness =
    testGroup
        "replacements"
        [ behaviourTest harness program occurrences control optimisation
        | (program, occurrences, control) <-
            [ (scope, map ((PlusToMinus,) . fst) outOfScopePluses <> [(PlusToMinus, occurrence) | (occurrence, _, _) <- orderPluses] <> [(MinusToPlus, hiddenPlusMinus)], listedSite)
            , (shadowing, map (PlusToMinus,) shadowedPluses <> [(PlusToMinus, nestedPlus), (MinusToPlus, plusArgumentMinus), (PlusToMinus, mutualPlus)], untouchedSite)
            , (negation, map ((PlusToMinus,) . fst) negationPluses, spacedSite)
            ]
        , optimisation <- [minBound .. maxBound]
        ]

behaviourTest :: Harness -> Program -> [(Variant, Occurrence)] -> Site -> Optimisation -> TestTree
behaviourTest harness program occurrences control optimisation =
    testCase ("switches no candidate whose replacement would mean something else, while an accepted site switches, for " <> programDirectory program <> " at " <> show optimisation)
        . withWorkspace
        $ \workspace -> do
            _ <- buildInstrumented harness workspace optimisation program (programModules program)
            for_ occurrences $ \(variant, occurrence) -> do
                mutant <- mutantIdFor variant occurrence
                run <- runProgram workspace (activeEnvironment mutant)
                assertEqual ("the run with the id that the operator at " <> show occurrence <> " would have") (printing (programBaseline program)) run
            mutant <- siteId control
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines program control)
