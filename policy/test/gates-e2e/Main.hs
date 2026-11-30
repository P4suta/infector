{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless, (>=>))
import Data.ByteString qualified as ByteString
import Data.Foldable (for_, traverse_)
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Harness (
    FixtureKind (AcceptedFixture, RejectedFixture),
    WarningConfiguration (CompilerDefaults, RepositoryWarnings),
    assembleProject,
    assembleRepository,
    assertFindings,
    fixture,
    locateEnvironment,
    withScratch,
 )
import Infector.Policy.Gate (Gate (gateName), Target (Target), Verdict (Accepted))
import Infector.Policy.Gates (gates, warnings)
import Infector.Policy.Report (GateResult (Ran), Report (reportStandardOutput), reportResults)
import Infector.Policy.Run (runGate)
import System.Directory (findExecutable)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, withBinaryFile)
import System.Process (
    CreateProcess (cwd, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    proc,
    waitForProcess,
    withCreateProcess,
 )
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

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
            , testGroup
                "repository-gates"
                [ testCase "check accepts an unmodified copy of the repository with every gate" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    run <- runRepositoryGates repository ["check"]
                    assertExit ExitSuccess run
                    assertContains StandardOutput (map acceptedLine gates) run
                    assertStream StandardError "" run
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

scratchRepository :: FilePath -> IO FilePath
scratchRepository scratch = do
    environment <- locateEnvironment
    assembleRepository environment scratch

-- | The report line of a gate that accepted its files.
acceptedLine :: Gate -> Text
acceptedLine gate = reportStandardOutput (reportResults [Ran (gateName gate) Accepted])

-- | The exit status and the separately captured streams of one run of the developer command.
type CommandRun :: Type
data CommandRun = CommandRun
    { runExitCode :: ExitCode
    , runStandardOutput :: Text
    , runStandardError :: Text
    }
    deriving stock (Show)

{- | Runs the developer command that cabal built for this suite in a directory, with standard input at its end.
Cabal puts the executable on the search path of the suite because the suite names it in @build-tool-depends@.
-}
runRepositoryGates :: FilePath -> [String] -> IO CommandRun
runRepositoryGates directory arguments = do
    found <- findExecutable "repository-gates"
    executable <- maybe (assertFailure "repository-gates is not on the search path; run this suite through cabal") pure found
    withScratch $ \capture -> do
        let outputPath = capture </> "stdout"
            errorPath = capture </> "stderr"
        exitCode <-
            withBinaryFile outputPath WriteMode $ \outputHandle ->
                withBinaryFile errorPath WriteMode $ \errorHandle ->
                    withCreateProcess
                        (proc executable arguments)
                            { cwd = Just directory
                            , std_in = CreatePipe
                            , std_out = UseHandle outputHandle
                            , std_err = UseHandle errorHandle
                            }
                        (\input _ _ process -> traverse_ hClose input >> waitForProcess process)
        CommandRun exitCode <$> readUtf8 outputPath <*> readUtf8 errorPath
  where
    readUtf8 :: FilePath -> IO Text
    readUtf8 path = decodeUtf8Lenient <$> ByteString.readFile path

type Stream :: Type
data Stream = StandardOutput | StandardError
    deriving stock (Show)

streamText :: Stream -> CommandRun -> Text
streamText StandardOutput = runStandardOutput
streamText StandardError = runStandardError

assertExit :: ExitCode -> CommandRun -> Assertion
assertExit expected run =
    unless (runExitCode run == expected) . assertFailure $
        "expected exit status " <> show expected <> "; " <> describe run

assertStream :: Stream -> Text -> CommandRun -> Assertion
assertStream stream expected run =
    unless (streamText stream run == expected) . assertFailure $
        "expected " <> show stream <> " to be " <> show expected <> "; " <> describe run

assertContains :: Stream -> [Text] -> CommandRun -> Assertion
assertContains stream fragments run =
    for_ fragments $ \fragment ->
        unless (fragment `Text.isInfixOf` streamText stream run) . assertFailure $
            show stream <> " does not contain " <> show fragment <> "; " <> describe run

describe :: CommandRun -> String
describe run =
    "the command exited with "
        <> show (runExitCode run)
        <> "\nstandard output:\n"
        <> Text.unpack (runStandardOutput run)
        <> "\nstandard error:\n"
        <> Text.unpack (runStandardError run)
