{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad ((>=>))
import Data.Text (Text)
import Harness (
    FixtureKind (AcceptedFixture, RejectedFixture),
    WarningConfiguration (CompilerDefaults, RepositoryWarnings),
    assembleProject,
    assertFindings,
    fixture,
    locateEnvironment,
    withScratch,
 )
import Infector.Policy.Gate (Target (Target), Verdict (Accepted))
import Infector.Policy.Gates (warnings)
import Infector.Policy.Run (runGate)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

main :: IO ()
main =
    defaultMain $
        testGroup
            "gates-e2e"
            [ testGroup
                "warnings"
                [ rejects "missing-signature" "Greeting.hs"
                , rejects "type-error" "Count.hs"
                , rejects "incomplete-pattern" "Signal.hs"
                , testCase "accepts annotated" . withScratch $ \scratch -> do
                    verdict <- build RepositoryWarnings AcceptedFixture "annotated" scratch
                    verdict @?= Accepted
                , testCase "takes its warning selection from cabal/warnings.project alone" . withScratch $ \scratch -> do
                    verdict <- build CompilerDefaults RejectedFixture "missing-signature" scratch
                    verdict @?= Accepted
                ]
            ]

rejects :: FilePath -> Text -> TestTree
rejects name file =
    testCase ("rejects " <> name <> " and names it") . withScratch $
        build RepositoryWarnings RejectedFixture name >=> assertFindings [file]

build :: WarningConfiguration -> FixtureKind -> FilePath -> FilePath -> IO Verdict
build configuration kind name scratch = do
    environment <- locateEnvironment
    package <- fixture environment warnings kind name
    project <- assembleProject environment configuration package scratch
    runGate environment warnings [Target project]
