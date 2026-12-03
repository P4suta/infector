{-# LANGUAGE OverloadedStrings #-}

module BoundaryCampaign (boundaryTests) where

import CapturedRun (CapturedRun (runExitCode), describeRun, runCaptured)
import Data.List (isPrefixOf)
import FixtureTree (copyFixture)
import NativeReport (Mutant (mutantOperator, mutantOriginal, mutantReplacement, mutantStatus), MutantStatus (Survived), Report (reportFiles), ReportedFile (reportedMutants), readReport)
import PluginBuild (PluginBuild (pluginPackageDb, pluginUnitId), locatePluginBuild)
import System.Directory (canonicalizePath, findExecutable, makeAbsolute)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure, testCase)

boundaryTests :: TestTree
boundaryTests =
    testGroup
        "age boundary"
        [ testCase "seventeen and nineteen miss the inclusive boundary" $
            withEligibility $ \_ run -> do
                (result, mutants) <- run []
                assertEqual (describeRun result) (ExitFailure 1) (runExitCode result)
                assertEqual
                    "replacement and status"
                    [("comparison-boundary", ">=", ">", Survived)]
                    [(mutantOperator mutant, mutantOriginal mutant, mutantReplacement mutant, mutantStatus mutant) | mutant <- mutants]
        ]

withEligibility :: (FilePath -> ([String] -> IO (CapturedRun, [Mutant])) -> Assertion) -> Assertion
withEligibility action = withSystemTempDirectory "infector-eligibility" $ \temporary -> do
    scratch <- canonicalizePath temporary
    let project = scratch </> "project"
        report = scratch </> "report.json"
    copyFixture ("fixtures" </> "e2e" </> "eligibility") project
    executable <- findExecutable "infector" >>= maybe (assertFailure "missing infector executable") makeAbsolute
    plugin <- locatePluginBuild
    environment <- filter (not . isPrefixOf "INFECTOR_" . fst) <$> getEnvironment
    let run arguments = do
            result <- runCaptured project executable (["run", "--plugin-package-db", pluginPackageDb plugin, "--plugin-unit-id", pluginUnitId plugin, "--report", "json=" <> report] <> arguments) environment
            decoded <- readReport report >>= either (assertFailure . (describeRun result <>)) pure
            pure (result, concatMap reportedMutants (reportFiles decoded))
    action project run
