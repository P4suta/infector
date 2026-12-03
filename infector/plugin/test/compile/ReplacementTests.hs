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
import Infector.Ghc.Catalog (Catalog)
import SwitchBuilds (activeEnvironment, buildWith, catalogPlugin, printing, runProgram, siteId)
import SwitchPrograms (
    Occurrence,
    Program (programBaseline, programDirectory, programModules),
    Site,
    Variant (MinusToPlus, PlusToDivide, PlusToMinus, PlusToNegate),
    activeLines,
    differenceSite,
    displacedSectionPlus,
    divideCatalog,
    hiddenPlusMinus,
    listedSite,
    mutantIdFor,
    mutualPlus,
    negateCatalog,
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
    validation,
    validationPluses,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

replacementTests :: Harness -> TestTree
replacementTests harness =
    testGroup
        "replacements"
        [ behaviourTest harness program catalog occurrences control optimisation
        | (program, catalog, occurrences, control) <-
            [ (scope, Nothing, map ((PlusToMinus,) . fst) outOfScopePluses <> [(PlusToMinus, occurrence) | (occurrence, _, _) <- orderPluses] <> [(MinusToPlus, hiddenPlusMinus)], listedSite)
            , (shadowing, Nothing, map (PlusToMinus,) shadowedPluses <> [(PlusToMinus, nestedPlus), (MinusToPlus, plusArgumentMinus), (PlusToMinus, mutualPlus)], untouchedSite)
            , (negation, Nothing, map ((PlusToMinus,) . fst) negationPluses <> [(PlusToMinus, displacedSectionPlus)], spacedSite)
            , (validation, Just ("plus-to-negate", negateCatalog), map (PlusToNegate,) validationPluses, differenceSite)
            , (validation, Just ("plus-to-divide", divideCatalog), map (PlusToDivide,) validationPluses, differenceSite)
            ]
        , optimisation <- [minBound .. maxBound]
        ]

behaviourTest :: Harness -> Program -> Maybe (String, Catalog) -> [(Variant, Occurrence)] -> Site -> Optimisation -> TestTree
behaviourTest harness program catalog occurrences control optimisation =
    testCase
        ( "switches no candidate whose replacement would mean something else, while an accepted site switches, for "
            <> programDirectory program
            <> maybe "" ((" with the catalog " <>) . fst) catalog
            <> " at "
            <> show optimisation
        )
        . withWorkspace
        $ \workspace -> do
            _ <- buildWith (catalogPlugin (snd <$> catalog)) harness workspace optimisation program (programModules program)
            for_ occurrences $ \(variant, occurrence) -> do
                mutant <- mutantIdFor variant occurrence
                run <- runProgram workspace (activeEnvironment mutant)
                assertEqual ("the run with the id that the operator at " <> show occurrence <> " would have") (printing (programBaseline program)) run
            mutant <- siteId control
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines program control)
