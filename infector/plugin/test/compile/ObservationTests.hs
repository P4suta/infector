{- | The observations of runs and the oracle that compares them.
The oracle's cases build observations by hand, so they need no run.
-}
module ObservationTests (observationTests) where

import Harness.Observation (
    Difference (DeadlinePassed, ErrorsDiffer, ExitCodesDiffer, OutputsDiffer),
    Observation (Finished, PassedDeadline),
    RunInPair (FirstRun, SecondRun),
    firstDifference,
 )
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

observationTests :: TestTree
observationTests = testGroup "observations" [oracleTests]

oracleTests :: TestTree
oracleTests =
    testGroup
        "oracle"
        [ testCase "names the first difference in the order of a passed deadline, the exit code, standard output, and standard error" $
            [ firstDifference (Finished ExitSuccess "a\n" "") (Finished ExitSuccess "a\n" "")
            , firstDifference (Finished ExitSuccess "a\n" "e") (Finished (ExitFailure 1) "b\n" "f")
            , firstDifference (Finished ExitSuccess "a\n" "e") (Finished ExitSuccess "b\n" "f")
            , firstDifference (Finished ExitSuccess "a\n" "e") (Finished ExitSuccess "a\n" "f")
            , firstDifference PassedDeadline (Finished (ExitFailure 1) "b\n" "f")
            , firstDifference (Finished ExitSuccess "" "") PassedDeadline
            ]
                @?= [ Nothing
                    , Just (ExitCodesDiffer ExitSuccess (ExitFailure 1))
                    , Just (OutputsDiffer "a\n" "b\n")
                    , Just (ErrorsDiffer "e" "f")
                    , Just (DeadlinePassed FirstRun)
                    , Just (DeadlinePassed SecondRun)
                    ]
        , testCase "never calls two runs that passed their deadlines equal" $
            (firstDifference PassedDeadline PassedDeadline, firstDifference (Finished ExitSuccess "" "") (Finished ExitSuccess "" ""))
                @?= (Just (DeadlinePassed FirstRun), Nothing)
        , testProperty "gives the one component in which two finished runs differ, with both values" oneComponentDiffers
        ]

{- | Two finished runs that differ in one component give that component, with the first and the second value, as the difference.
Two equal finished runs give none.
-}
oneComponentDiffers :: Property
oneComponentDiffers = property $ do
    code <- forAll genExitCode
    output <- forAll genStream
    errors <- forAll genStream
    otherCode <- forAll (Gen.filter (/= code) genExitCode)
    otherOutput <- forAll (Gen.filter (/= output) genStream)
    otherErrors <- forAll (Gen.filter (/= errors) genStream)
    [ firstDifference (Finished code output errors) (Finished code output errors)
        , firstDifference (Finished code output errors) (Finished otherCode output errors)
        , firstDifference (Finished code output errors) (Finished code otherOutput errors)
        , firstDifference (Finished code output errors) (Finished code output otherErrors)
        ]
        === [Nothing, Just (ExitCodesDiffer code otherCode), Just (OutputsDiffer output otherOutput), Just (ErrorsDiffer errors otherErrors)]

genExitCode :: Gen ExitCode
genExitCode = Gen.element [ExitSuccess, ExitFailure 1, ExitFailure 2, ExitFailure 3]

-- | The text of a stream, with line feeds among its characters.
genStream :: Gen String
genStream = Gen.string (Range.linear 0 12) (Gen.frequency [(8, Gen.alphaNum), (2, pure '\n'), (1, pure ' ')])
