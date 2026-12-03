{-# LANGUAGE OverloadedStrings #-}

module BoundaryCampaign (boundaryTests, withEligibility) where

import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun, runCaptured)
import Control.Monad (when)
import Data.ByteString.Char8 qualified as Bytes
import Data.List (isPrefixOf)
import Data.Text qualified as Text
import FixtureTree (copyFixture)
import NativeReport (Mutant (mutantId, mutantOperator, mutantOriginal, mutantReplacement, mutantStatus), MutantStatus (Killed, Survived), Report (reportFiles), ReportedFile (reportedMutants), readReport)
import PluginBuild (PluginBuild (pluginPackageDb, pluginUnitId), locatePluginBuild)
import System.Directory (canonicalizePath, doesFileExist, findExecutable, makeAbsolute, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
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
        , testCase "takes the union of reach from two passing baselines" $
            withEligibility $ \project run -> do
                Bytes.writeFile (project </> "test/Main.hs") (Bytes.unlines ["module Main where", "import Eligibility (eligible)", "import System.IO.Error (tryIOError)", "main :: IO ()", "main = do", "  previous <- tryIOError (readFile \"first-run\")", "  case previous of", "    Left _ -> writeFile \"first-run\" \"seen\"", "    Right _ -> print (eligible 19 18)"])
                (result, mutants) <- run []
                assertEqual (describeRun result) [Survived] (map mutantStatus mutants)
        , testCase "a failure in the second baseline stops mutant testing" $
            withEligibility $ \project run -> do
                Bytes.writeFile (project </> "test/Main.hs") (Bytes.unlines ["module Main where", "import System.IO.Error (tryIOError)", "import System.Exit (exitFailure)", "main :: IO ()", "main = do", "  previous <- tryIOError (readFile \"first-run\")", "  case previous of", "    Left _ -> writeFile \"first-run\" \"seen\"", "    Right _ -> exitFailure"])
                (result, _) <- run []
                assertEqual (describeRun result) (ExitFailure 3) (runExitCode result)
        , testCase "replays only the requested mutant" $
            withEligibility $ \project run -> do
                Bytes.appendFile (project </> "src/Eligibility.hs") "\nextra :: Int -> Int\nextra n = n + 1\n"
                (_, allMutants) <- run []
                assertEqual "two available mutants" 2 (length allMutants)
                boundary <- boundaryId allMutants
                (result, selected) <- run ["--mutant", Text.unpack boundary]
                assertEqual (describeRun result) [(boundary, Survived)] [(mutantId m, mutantStatus m) | m <- selected]
        , testCase "testing age eighteen kills the same mutant and a source edit explains its disappearance" $
            withEligibility $ \project run -> do
                (_, initial) <- run []
                boundary <- boundaryId initial
                let suite = project </> "test/Main.hs"
                original <- Bytes.readFile suite
                Bytes.writeFile suite (Bytes.unlines (init (Bytes.lines original) <> ["main = unless (not (eligible 17 18) && eligible 18 18 && eligible 19 18) exitFailure"]))
                (result, killed) <- run ["--mutant", Text.unpack boundary]
                assertEqual (describeRun result) (ExitSuccess, [(boundary, Killed)]) (runExitCode result, [(mutantId m, mutantStatus m) | m <- killed])
                assertBool (describeRun result) (("killed " <> boundary) `Text.isInfixOf` runStandardError result)
                Bytes.writeFile (project </> "src/Eligibility.hs") "module Eligibility (eligible) where\neligible :: Int -> Int -> Bool\neligible a b = not (a < b)\n"
                (missing, _) <- run ["--mutant", Text.unpack boundary]
                assertBool (describeRun missing) (runExitCode missing /= ExitSuccess && "absent from the current sources" `Text.isInfixOf` runStandardError missing)
        ]

boundaryId :: [Mutant] -> IO Text.Text
boundaryId mutants = case [mutantId m | m <- mutants, mutantOriginal m == ">="] of
    [identifier] -> pure identifier
    _ -> assertFailure "expected one inclusive boundary"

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
            present <- doesFileExist report
            when present (removeFile report)
            result <- runCaptured project executable (["run", "--plugin-package-db", pluginPackageDb plugin, "--plugin-unit-id", pluginUnitId plugin, "--report", "json=" <> report] <> arguments) environment
            written <- doesFileExist report
            mutants <- if written then concatMap reportedMutants . reportFiles <$> (readReport report >>= either (assertFailure . (describeRun result <>)) pure) else pure []
            pure (result, mutants)
    action project run
