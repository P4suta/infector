{-# LANGUAGE OverloadedStrings #-}

module BoundaryCampaign (boundaryTests) where

import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun, runCaptured)
import Data.List (isPrefixOf)
import Data.Text qualified as Text
import FixtureTree (copyFixture)
import NativeReport (Mutant (mutantId, mutantOperator, mutantOriginal, mutantReplacement, mutantStatus), MutantStatus (Survived), Report (reportFiles), ReportedFile (reportedMutants), readReport)
import PluginBuild (PluginBuild (pluginPackageDb, pluginUnitId), locatePluginBuild)
import System.Directory (canonicalizePath, findExecutable, makeAbsolute)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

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
        , testCase "prints the missed change, reaching suite, and replay command" $
            withEligibility $ \_ run -> do
                (result, mutants) <- run []
                case mutants of
                    [mutant] ->
                        mapM_
                            (\line -> assertBool (describeRun result) (line `Text.isInfixOf` runStandardError result))
                            ["src/Eligibility.hs:4:31", "- eligible age minimumAge = age >= minimumAge", "+ eligible age minimumAge = age > minimumAge", "eligibility:test:ages", "infector run --mutant " <> mutantId mutant]
                    _ -> assertFailure (describeRun result)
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
