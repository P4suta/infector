-- | The exit statuses of @infector@ and the status of a completed campaign.
module ExitStatusTests (exitStatusTests) where

import Infector.Core.ExitStatus (
    ExitStatus (BaselineFailed, BuildFailed, GatePassed, InconclusiveResults, InfrastructureError, Interrupted, UndetectedMutants, UsageError),
    exitStatusCode,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

exitStatusTests :: TestTree
exitStatusTests =
    testGroup
        "exit status"
        [ testCase "gives each status its code" $
            [(status, exitStatusCode status) | status <- [GatePassed, UndetectedMutants, InconclusiveResults, BaselineFailed, BuildFailed, InfrastructureError, UsageError, Interrupted]]
                @?= [ (GatePassed, 0)
                    , (UndetectedMutants, 1)
                    , (InconclusiveResults, 2)
                    , (BaselineFailed, 3)
                    , (BuildFailed, 4)
                    , (InfrastructureError, 5)
                    , (UsageError, 64)
                    , (Interrupted, 130)
                    ]
        ]
