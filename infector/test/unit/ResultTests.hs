{-# LANGUAGE OverloadedStrings #-}

-- | The statuses of mutants, the classification of a mutant from its runs, and the summary of a campaign.
module ResultTests (resultTests) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Infector.Core.Result (
    Classification (Decided),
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
        ]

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
