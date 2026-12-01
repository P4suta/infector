{-# LANGUAGE OverloadedStrings #-}

-- | The statuses of mutants, the classification of a mutant from its runs, and the summary of a campaign.
module ResultTests (resultTests) where

import Infector.Core.Result (
    MutantStatus (Ignored, Killed, NotActivated, NotReached, OutputLimit, Survived, Timeout),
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
        ]
