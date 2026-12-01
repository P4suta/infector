{-# LANGUAGE OverloadedStrings #-}

-- | The command lines of a run of a list of suites, and the report of how the build and each suite ended.
module SuiteRunTests (suiteRunTests) where

import Infector.Policy.Report (Report (Report))
import Infector.Policy.SuiteRun (
    BuildEnding (BuildEnded, BuildWithoutCabal),
    SuitePlan (SuitePlan),
    SuiteRun (SuiteRun),
    suitePlan,
    suiteRunReport,
 )
import Infector.Policy.Suites (SuiteTarget (SuiteTarget))
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

suiteRunTests :: TestTree
suiteRunTests = testGroup "suite runs" [planTests, reportTests]

alpha, beta, gamma :: SuiteTarget
alpha = SuiteTarget "alpha" "alpha-test"
beta = SuiteTarget "beta" "beta-test"
gamma = SuiteTarget "beta" "gamma-test"

planTests :: TestTree
planTests =
    testGroup
        "suitePlan"
        [ testCase "builds every listed target in one build first, and then tests each suite in an invocation of its own, in the order of the list" $
            suitePlan [alpha, beta, gamma]
                @?= SuitePlan
                    ["build", "alpha:test:alpha-test", "beta:test:beta-test", "beta:test:gamma-test"]
                    [(alpha, ["test", "alpha:test:alpha-test"]), (beta, ["test", "beta:test:beta-test"]), (gamma, ["test", "beta:test:gamma-test"])]
        ]

reportTests :: TestTree
reportTests =
    testGroup
        "suiteRunReport"
        [ testCase "names the passed build and each passed suite in order, and exits 0" $
            suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(alpha, Just ExitSuccess), (beta, Just ExitSuccess)])
                @?= Report "build: passed\nalpha:test:alpha-test: passed\nbeta:test:beta-test: passed\n" "" ExitSuccess
        , testCase "names a failing suite with its status between passed ones, and exits 1" $
            suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(alpha, Just ExitSuccess), (beta, Just (ExitFailure 1)), (gamma, Just ExitSuccess)])
                @?= Report "build: passed\nalpha:test:alpha-test: passed\nbeta:test:beta-test: failed with status 1\nbeta:test:gamma-test: passed\n" "" (ExitFailure 1)
        , testCase "names a suite that a signal ended by the signal's number" $
            suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(alpha, Just (ExitFailure (-9)))])
                @?= Report "build: passed\nalpha:test:alpha-test: ended by signal 9\n" "" (ExitFailure 1)
        , testCase "names a failed build with its status and every suite as not run, and exits 1" $
            suiteRunReport (SuiteRun (BuildEnded (ExitFailure 1)) [(alpha, Nothing), (beta, Nothing)])
                @?= Report "build: failed with status 1\nalpha:test:alpha-test: not run, because the build failed\nbeta:test:beta-test: not run, because the build failed\n" "" (ExitFailure 1)
        , testCase "names a build that a signal ended, with every suite as not run" $
            suiteRunReport (SuiteRun (BuildEnded (ExitFailure (-15))) [(alpha, Nothing)])
                @?= Report "build: ended by signal 15\nalpha:test:alpha-test: not run, because the build failed\n" "" (ExitFailure 1)
        , testCase "names a missing cabal for the build and every suite, and exits 1" $
            suiteRunReport (SuiteRun BuildWithoutCabal [(alpha, Nothing)])
                @?= Report "build: not run, missing tool cabal\nalpha:test:alpha-test: not run, because cabal is missing\n" "" (ExitFailure 1)
        , testCase "names a suite without a status after a passed build as not run, and exits 1" $
            suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(alpha, Just ExitSuccess), (beta, Nothing)])
                @?= Report "build: passed\nalpha:test:alpha-test: passed\nbeta:test:beta-test: not run\n" "" (ExitFailure 1)
        , testCase "refuses an empty list of suites after a passed build, with status 1" $
            suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [])
                @?= Report "build: passed\nno suite listed\n" "" (ExitFailure 1)
        ]
