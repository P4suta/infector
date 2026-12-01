{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_, traverse_)
import Data.Kind (Type)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Harness (
    FixtureKind (AcceptedFixture, RejectedFixture),
    WarningConfiguration (CompilerDefaults, RepositoryWarnings),
    assembleProject,
    assembleRepository,
    assertFindings,
    copyTree,
    fixture,
    locateEnvironment,
    withScratch,
 )
import Infector.Policy.Command (usageText)
import Infector.Policy.Gate (
    Environment (repositoryRoot),
    Gate (gateName),
    GateName (gateNameText),
    Target (Target),
    Verdict (Accepted),
 )
import Infector.Policy.Gates (commitMessage, fixtureRoots, formatCabal, formatHaskell, gates, warnings)
import Infector.Policy.Report (GateResult (Ran), Report (reportStandardOutput), nothingToCheck, reportResults)
import Infector.Policy.Run (runGate)
import Infector.Policy.SuiteRun (BuildEnding (BuildEnded), SuiteRun (SuiteRun), suiteRunReport)
import Infector.Policy.Suites (SuiteTarget (SuiteTarget), fastSuites, renderSuiteTarget)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, listDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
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
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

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
                    assertStream StandardOutput (reportStandardOutput (reportResults [Ran (gateName gate) Accepted | gate <- gates])) run
                    assertStream StandardError "" run
                , testCase "staged rejects a Haskell source with a formatting defect and names the gate and the file" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    _ <- appendBlankLines repository haskellSource
                    run <- runRepositoryGates repository ["staged", haskellSource]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput [gateNameText (gateName formatHaskell), Text.pack haskellSource] run
                    assertStream StandardError "" run
                , testCase "format restores a Haskell source with a formatting defect, which staged then accepts, and leaves fixtures alone" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    fixturesBefore <- fixtureSnapshot repository
                    original <- appendBlankLines repository haskellSource
                    formatted <- runRepositoryGates repository ["format"]
                    assertExit ExitSuccess formatted
                    assertStream StandardError "" formatted
                    checked <- runRepositoryGates repository ["staged", haskellSource]
                    assertExit ExitSuccess checked
                    assertContains StandardOutput [acceptedLine formatHaskell] checked
                    assertStream StandardError "" checked
                    repaired <- ByteString.readFile (repository </> haskellSource)
                    assertBool "format left the source different from its content before the defect" (repaired == original)
                    fixturesAfter <- fixtureSnapshot repository
                    assertBool "format rewrote a file below a fixture root" (fixturesAfter == fixturesBefore)
                , testCase "staged rejects a package description with a layout defect, which format restores" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    original <- appendBlankLines repository packageDescription
                    rejected <- runRepositoryGates repository ["staged", packageDescription]
                    assertExit (ExitFailure 1) rejected
                    assertContains StandardOutput [gateNameText (gateName formatCabal), Text.pack packageDescription] rejected
                    formatted <- runRepositoryGates repository ["format"]
                    assertExit ExitSuccess formatted
                    accepted <- runRepositoryGates repository ["staged", packageDescription]
                    assertExit ExitSuccess accepted
                    assertContains StandardOutput [acceptedLine formatCabal] accepted
                    repaired <- ByteString.readFile (repository </> packageDescription)
                    assertBool "format left the package description different from its content before the defect" (repaired == original)
                , testCase "staged runs every gate after a rejection and names each rejected gate with its file" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    _ <- appendBlankLines repository haskellSource
                    _ <- appendBlankLines repository packageDescription
                    run <- runRepositoryGates repository ["staged", haskellSource, packageDescription]
                    assertExit (ExitFailure 1) run
                    assertContains
                        StandardOutput
                        [ gateNameText (gateName formatHaskell)
                        , Text.pack haskellSource
                        , gateNameText (gateName formatCabal)
                        , Text.pack packageDescription
                        ]
                        run
                    assertStream StandardError "" run
                , testCase "staged exempts a defective file below a fixture root and says that nothing remains to check" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    present <- doesFileExist (repository </> defectiveFixture)
                    assertBool ("the scratch repository lacks the fixture " <> defectiveFixture) present
                    run <- runRepositoryGates repository ["staged", defectiveFixture]
                    assertExit ExitSuccess run
                    assertStream StandardOutput (reportStandardOutput nothingToCheck) run
                    assertStream StandardError "" run
                , testCase "staged ignores a path that no longer exists and says that nothing remains to check" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    run <- runRepositoryGates repository ["staged", removedSource]
                    assertExit ExitSuccess run
                    assertStream StandardOutput (reportStandardOutput nothingToCheck) run
                    assertStream StandardError "" run
                , testCase "check refuses a directory without cabal.project with status 64 and names the file" . withScratch $ \scratch -> do
                    environment <- locateEnvironment
                    let directory = scratch </> "elsewhere"
                    createDirectoryIfMissing True (directory </> "policy")
                    copyTree (repositoryRoot environment </> packageDescription) (directory </> packageDescription)
                    run <- runRepositoryGates directory ["check"]
                    assertExit (ExitFailure 64) run
                    assertStream StandardOutput "" run
                    assertContains StandardError ["cabal.project", usageText] run
                , testCase "check refuses a directory without the policy package description with status 64 and names the file" . withScratch $ \scratch -> do
                    environment <- locateEnvironment
                    let directory = scratch </> "elsewhere"
                    createDirectoryIfMissing True directory
                    copyTree (repositoryRoot environment </> "cabal.project") (directory </> "cabal.project")
                    run <- runRepositoryGates directory ["check"]
                    assertExit (ExitFailure 64) run
                    assertStream StandardOutput "" run
                    assertContains StandardError [Text.pack packageDescription, usageText] run
                , testCase "test builds a fresh copy, runs every fast suite, names each, and keeps going after a failing suite" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    passing <- runRepositoryGates repository ["test"]
                    assertExit ExitSuccess passing
                    assertContains StandardOutput ("build: passed" : [renderSuiteTarget suite <> ": passed" | suite <- fastSuites]) passing
                    assertStream StandardOutput (reportStandardOutput (suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(suite, Just ExitSuccess) | suite <- fastSuites]))) passing
                    removeDirectoryRecursive (repository </> lintFixture)
                    failing <- runRepositoryGates repository ["test"]
                    assertExit (ExitFailure 1) failing
                    assertContains StandardOutput [renderSuiteTarget policySuite <> ": failed with status 1"] failing
                    assertStream
                        StandardOutput
                        (reportStandardOutput (suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(suite, Just (if suite == policySuite then ExitFailure 1 else ExitSuccess)) | suite <- fastSuites])))
                        failing
                , testCase "an unknown command exits with status 64 and the usage text" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    run <- runRepositoryGates repository ["verify"]
                    assertExit (ExitFailure 64) run
                    assertStream StandardOutput "" run
                    assertContains StandardError ["verify", usageText] run
                ]
            , testGroup
                "commit-message"
                [ testCase "accepts the message file that git passes to the hook when the message passes every rule" . withScratch $ \scratch -> do
                    repository <- messageRepository scratch "fix: repair the gate\n\nThe body explains the change.\n"
                    run <- runRepositoryGates repository ["commit-message", commitMessageFile]
                    assertExit ExitSuccess run
                    assertStream StandardOutput (acceptedLine commitMessage) run
                    assertStream StandardError "" run
                , testCase "rejects a subject of 73 code points with status 1 and names the gate and the number" . withScratch $ \scratch -> do
                    repository <- messageRepository scratch ("docs: " <> Text.replicate 67 "a" <> "\n")
                    run <- runRepositoryGates repository ["commit-message", commitMessageFile]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput [gateNameText (gateName commitMessage), "73"] run
                    assertStream StandardError "" run
                , testCase "rejects a message file that doesn't exist with status 1 and names the file" . withScratch $ \scratch -> do
                    repository <- messageRepository scratch "fix: repair the gate\n"
                    run <- runRepositoryGates repository ["commit-message", "COMMIT_EDITMSG"]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput [gateNameText (gateName commitMessage), "COMMIT_EDITMSG"] run
                    assertStream StandardError "" run
                ]
            ]

-- | The path, relative to the repository root, at which git passes the message to the hook for commit messages.
commitMessageFile :: FilePath
commitMessageFile = ".git" </> "COMMIT_EDITMSG"

{- | A scratch directory with the files that identify the repository root and a message at the path that git passes to its hook, which returns the directory.
The command for commit messages reads nothing else, so the directory holds no other file of the repository.
-}
messageRepository :: FilePath -> Text -> IO FilePath
messageRepository scratch message = do
    environment <- locateEnvironment
    let repository = scratch </> "repository"
    createDirectoryIfMissing True (repository </> "policy")
    createDirectoryIfMissing True (repository </> ".git")
    copyTree (repositoryRoot environment </> "cabal.project") (repository </> "cabal.project")
    copyTree (repositoryRoot environment </> packageDescription) (repository </> packageDescription)
    ByteString.writeFile (repository </> commitMessageFile) (encodeUtf8 message)
    pure repository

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

haskellSource :: FilePath
haskellSource = "policy" </> "src" </> "Infector" </> "Policy" </> "Gate.hs"

packageDescription :: FilePath
packageDescription = "policy" </> "infector-policy.cabal"

defectiveFixture :: FilePath
defectiveFixture = "policy" </> "fixtures" </> "format-haskell" </> "rejected" </> "irregular-spacing" </> "Scoreboard.hs"

{- | An accepted fixture that the fast policy suite needs, so a copy without it fails that suite alone, without a rebuild.
The scratch copy is fresh, so its first run of @test@ fails under the shape that raced with Cabal-9341.
That shape is one test invocation of every fast suite without a build first.
Only the example of the plan in the fast suite pins that the build comes first, since one invocation per suite passed in a fresh build directory without it.
-}
lintFixture :: FilePath
lintFixture = "policy" </> "fixtures" </> "lint" </> "accepted" </> "concat-map"

-- | The fast policy suite, which fails in a copy without the fixture of the lint gate.
policySuite :: SuiteTarget
policySuite = SuiteTarget "infector-policy" "gates"

removedSource :: FilePath
removedSource = "policy" </> "src" </> "Infector" </> "Policy" </> "Removed.hs"

-- | Appends blank lines, which the formatters remove, to a file of the scratch repository and returns its earlier content.
appendBlankLines :: FilePath -> FilePath -> IO ByteString
appendBlankLines repository path = do
    original <- ByteString.readFile (repository </> path)
    ByteString.writeFile (repository </> path) (original <> "\n\n")
    pure original

-- | Every file below the fixture roots of the scratch repository with its content.
fixtureSnapshot :: FilePath -> IO [(FilePath, ByteString)]
fixtureSnapshot repository = concat <$> traverse (snapshot . (repository </>)) fixtureRoots
  where
    snapshot :: FilePath -> IO [(FilePath, ByteString)]
    snapshot path = do
        isDirectory <- doesDirectoryExist path
        if isDirectory
            then do
                entries <- sort <$> listDirectory path
                concat <$> traverse (snapshot . (path </>)) entries
            else (\content -> [(path, content)]) <$> ByteString.readFile path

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
