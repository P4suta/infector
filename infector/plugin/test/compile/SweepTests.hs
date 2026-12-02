{-# LANGUAGE OverloadedStrings #-}

{- | The sweeps over every switch program with every module of it mutable, at @-O0@ and @-O1@, through the oracle.
Each case builds a program with the plugin and compares observed runs of its executable with observed runs of builds without the plugin.
-}
module SweepTests (sweepTests) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (find, fold, for_)
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as Text
import Data.Traversable (for)
import Harness.Observation (Observation (Finished), comparisonDeadline, firstDifference, observeRun)
import Harness.Session (Harness, Optimisation)
import Harness.Workspace (Workspace, withWorkspace)
import PluginSessions (SessionFile, assertOnlyManifests)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildPlain, executableIn, moduleManifest, patchedCopy, siteId)
import SwitchPrograms (
    ExpectedModule (expectedFile, expectedRejected, expectedSites),
    Program (programDirectory, programModules),
    Site (siteChanges, siteDescription),
    SweptProgram (sweptModules, sweptProgram),
    activeLines,
    mutantRecord,
    sweptPrograms,
 )
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (dropExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

sweepTests :: Harness -> TestTree
sweepTests harness = testGroup "sweeps" [neutralitySweep harness, fidelitySweep harness]

{- | Neutrality: with every module mutable and no variable, the run of the instrumented build doesn't differ from the run of the build without the plugin.
A case whose program has a site that changes a printed line also activates the first such site's mutant in the same build.
That run must print the lines that the site changes, so a plugin that switches nothing fails the case.
-}
neutralitySweep :: Harness -> TestTree
neutralitySweep harness =
    testGroup "neutrality" [neutralityCase harness swept optimisation | swept <- sweptPrograms, optimisation <- [minBound .. maxBound]]

neutralityCase :: Harness -> SweptProgram -> Optimisation -> TestTree
neutralityCase harness swept optimisation =
    testCase ("runs like the build without the plugin when no variable is set, with every module mutable, for " <> programDirectory program <> " at " <> show optimisation)
        . withWorkspace
        $ \plainWorkspace -> withWorkspace $ \workspace -> do
            buildPlain harness plainWorkspace optimisation program
            _ <- buildInstrumented harness workspace optimisation program (programModules program)
            plain <- observe plainWorkspace []
            instrumented <- observe workspace []
            assertEqual "the first difference of the plain run and the instrumented run" Nothing (firstDifference plain instrumented)
            for_ (controlSite swept) $ \site -> do
                mutant <- siteId site
                active <- observe workspace (activeEnvironment mutant)
                assertEqual
                    ("the first difference of the lines that " <> siteDescription site <> " changes and the run with its mutant active")
                    Nothing
                    (firstDifference (printing (activeLines program site)) active)
  where
    program :: Program
    program = sweptProgram swept

{- | Fidelity: with every module mutable, the run with a mutant active doesn't differ from the run of the patched build.
The patched build compiles a copy of the program's sources with that mutant's replacement in place, without the plugin.
The copy's patch takes the span, the original, and the replacement from the expected record.
The case first expects the manifest of each module to be the encoder's output for the module's expected records.
Where the site changes a printed line, the active run must also differ from the run without a variable, so a plugin that switches nothing fails the case.
The case covers every accepted mutant of the program, and it names each mutant that fails at once.
A mutant whose site the run never reaches runs like the program without a variable, whatever the plugin puts at its site.
The unrepresentable program keeps no mutant, so the sweep has no case for it.
-}
fidelitySweep :: Harness -> TestTree
fidelitySweep harness =
    testGroup
        "fidelity"
        [fidelityCase harness swept optimisation | swept <- sweptPrograms, isJust (sweptModules swept), optimisation <- [minBound .. maxBound]]

fidelityCase :: Harness -> SweptProgram -> Optimisation -> TestTree
fidelityCase harness swept optimisation =
    testCase ("runs each mutant like the build without the plugin of the patched sources, with every module mutable, for " <> programDirectory program <> " at " <> show optimisation)
        . withWorkspace
        $ \workspace -> do
            (result, session) <- buildInstrumented harness workspace optimisation program (programModules program)
            assertOnlyManifests workspace result =<< traverse (expectedManifest workspace session program) modules
            inactive <- observe workspace []
            failures <- for [(expectedFile expected, site) | expected <- modules, site <- expectedSites expected] $ \(file, site) -> do
                record <- mutantRecord site
                mutant <- siteId site
                active <- observe workspace (activeEnvironment mutant)
                reference <- withWorkspace $ \patchedWorkspace -> do
                    patched <- patchedCopy patchedWorkspace program file record
                    buildPlain harness patchedWorkspace optimisation patched
                    observe patchedWorkspace []
                pure $
                    [siteDescription site <> ": the active run and the patched run differ: " <> show difference | Just difference <- [firstDifference active reference]]
                        <> [ siteDescription site <> ": the active run doesn't differ from the run without a variable"
                           | not (null (siteChanges site))
                           , isNothing (firstDifference inactive active)
                           ]
            assertEqual "the mutants whose active runs differ from their patched builds' runs, or change nothing that their sites change" [] (concat failures)
  where
    program :: Program
    program = sweptProgram swept

    modules :: [ExpectedModule]
    modules = fold (sweptModules swept)

-- | The name of the module in the expected module's file, and the manifest that the encoder gives for the module's expected records.
expectedManifest :: Workspace -> SessionFile -> Program -> ExpectedModule -> IO (String, ByteString)
expectedManifest workspace session program expected = do
    mutants <- traverse mutantRecord (expectedSites expected)
    rejected <- sequence (expectedRejected expected)
    (moduleName,) <$> moduleManifest workspace session program (Text.pack moduleName) (expectedFile expected) mutants rejected
  where
    moduleName :: String
    moduleName = dropExtension (expectedFile expected)

-- | The first site of the program that changes a printed line, whose activation the neutrality case checks.
controlSite :: SweptProgram -> Maybe Site
controlSite swept = find (not . null . siteChanges) (concatMap expectedSites (fold (sweptModules swept)))

-- | Observes a run of the executable that the workspace's build linked, with exactly this environment, under the comparison deadline.
observe :: Workspace -> [(String, String)] -> IO Observation
observe workspace = observeRun comparisonDeadline (executableIn workspace) []

-- | The observation of a run that prints these lines, each ended by a line feed, writes nothing to standard error, and exits successfully.
printing :: [String] -> Observation
printing printed = Finished ExitSuccess (Char8.pack (unlines printed)) ""
