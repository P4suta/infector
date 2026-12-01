{-# LANGUAGE OverloadedStrings #-}

-- | The statuses of mutants, the classification of a mutant from its runs, and the summary of a campaign.
module ResultTests (resultTests) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Infector.Core.Result (
    Classification (Decided, Undecided),
    MutantStatus (Ignored, Killed, NotActivated, NotReached, OutputLimit, Survived, Timeout),
    RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut),
    RunObservation (RunObservation),
    Witness (Unwitnessed, Witnessed),
    classifyMutant,
    renderMutantStatus,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

resultTests :: TestTree
resultTests =
    testGroup
        "result"
        [ testCase "renders each status as reports write it" $
            [(status, renderMutantStatus status) | status <- [Killed, Survived, NotReached, NotActivated, Timeout, OutputLimit, Ignored]]
                @?= [ (Killed, "killed")
                    , (Survived, "survived")
                    , (NotReached, "not-reached")
                    , (NotActivated, "not-activated")
                    , (Timeout, "timeout")
                    , (OutputLimit, "output-limit")
                    , (Ignored, "ignored")
                    ]
        , verdictTests
        , mutantResultTests
        ]

{- | The result of a mutant over the suites that reached it.
Each pair of the precedence puts the stronger verdict once on the first suite and once on the second, so the place of a suite never decides.
-}
mutantResultTests :: TestTree
mutantResultTests =
    testGroup
        "result of a mutant"
        [ testCase "classifies a mutant without a reaching suite as not-reached" $
            classifyMutant (Map.empty :: Map Text (Maybe RunObservation)) @?= Decided NotReached
        , testCase "classifies a mutant as killed when one suite killed it, while the other suite has no run" $
            [classifyAll [("a", killing), ("b", Nothing)], classifyAll [("a", Nothing), ("b", killing)]]
                @?= [Decided Killed, Decided Killed]
        , testCase "leaves a mutant undecided with exactly the suites without a run, in ascending order" $
            classifyAll [("c", surviving), ("b", Nothing), ("a", Nothing)] @?= Undecided ("a" :| ["b"])
        , testCase "leaves a mutant undecided when a suite timed out and another suite has no run" $
            [classifyAll [("a", timingOut), ("b", Nothing)], classifyAll [("a", Nothing), ("b", timingOut)]]
                @?= [Undecided ("b" :| []), Undecided ("a" :| [])]
        , testCase "leaves a mutant undecided when a failed run without a witness sits beside a suite without a run" $
            classifyAll [("a", unactivated Failed), ("b", Nothing)] @?= Undecided ("b" :| [])
        , testCase "leaves a mutant undecided when no suite has a run" $
            classifyAll [("b", Nothing), ("a", Nothing)] @?= Undecided ("a" :| ["b"])
        , testCase "classifies a mutant as survived when every suite passed with a witness" $
            classifyAll [("a", surviving), ("b", surviving)] @?= Decided Survived
        , precedes "killed" killing "timeout" timingOut Killed
        , precedes "killed" killing "output-limit" exceeding Killed
        , precedes "killed" killing "not-activated" (unactivated Passed) Killed
        , precedes "killed" killing "survived" surviving Killed
        , precedes "timeout" timingOut "output-limit" exceeding Timeout
        , precedes "timeout" timingOut "not-activated" (unactivated Passed) Timeout
        , precedes "timeout" timingOut "survived" surviving Timeout
        , precedes "output-limit" exceeding "not-activated" (unactivated Failed) OutputLimit
        , precedes "output-limit" exceeding "survived" surviving OutputLimit
        , precedes "not-activated" (unactivated Passed) "survived" surviving NotActivated
        ]
  where
    -- The result of two suites whose verdicts are this pair, with the stronger verdict on either suite.
    precedes :: String -> Maybe RunObservation -> String -> Maybe RunObservation -> MutantStatus -> TestTree
    precedes stronger strongerRun weaker weakerRun status =
        testCase ("lets " <> stronger <> " win over " <> weaker) $
            [classifyAll [("a", strongerRun), ("b", weakerRun)], classifyAll [("a", weakerRun), ("b", strongerRun)]]
                @?= [Decided status, Decided status]

    classifyAll :: [(Text, Maybe RunObservation)] -> Classification Text
    classifyAll = classifyMutant . Map.fromList

    killing :: Maybe RunObservation
    killing = Just (RunObservation Failed Witnessed)

    timingOut :: Maybe RunObservation
    timingOut = Just (RunObservation TimedOut Witnessed)

    exceeding :: Maybe RunObservation
    exceeding = Just (RunObservation ExceededOutputLimit Unwitnessed)

    unactivated :: RunEnding -> Maybe RunObservation
    unactivated ending = Just (RunObservation ending Unwitnessed)

    surviving :: Maybe RunObservation
    surviving = Just (RunObservation Passed Witnessed)

-- | The verdict of one run, as the result of a mutant that one suite reached and ran.
verdictTests :: TestTree
verdictTests =
    testGroup
        "verdict of one run"
        [ cell "a failed run with a witness as killed" Failed Witnessed Killed
        , cell "a run that timed out with a witness as timeout" TimedOut Witnessed Timeout
        , cell "a run that timed out without a witness as timeout" TimedOut Unwitnessed Timeout
        , cell "a run that exceeded the output limit with a witness as output-limit" ExceededOutputLimit Witnessed OutputLimit
        , cell "a run that exceeded the output limit without a witness as output-limit" ExceededOutputLimit Unwitnessed OutputLimit
        , cell "a passed run without a witness as not-activated" Passed Unwitnessed NotActivated
        , cell "a failed run without a witness as not-activated" Failed Unwitnessed NotActivated
        , cell "a passed run with a witness as survived" Passed Witnessed Survived
        ]
  where
    cell :: String -> RunEnding -> Witness -> MutantStatus -> TestTree
    cell description ending witness status =
        testCase ("classifies " <> description) $
            classifyMutant (Map.singleton ("layout-test" :: Text) (Just (RunObservation ending witness))) @?= Decided status
