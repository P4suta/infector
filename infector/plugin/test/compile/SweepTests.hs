{-# LANGUAGE OverloadedStrings #-}

{- | The sweeps over every switch program with every module of it mutable, at @-O0@ and @-O1@, through the oracle.
Each case builds a program with the plugin and compares observed runs of its executable with observed runs of builds without the plugin.
-}
module SweepTests (sweepTests) where

import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (find, fold, for_)
import Harness.Observation (Observation (Finished), comparisonDeadline, firstDifference, observeRun)
import Harness.Session (Harness, Optimisation)
import Harness.Workspace (Workspace, withWorkspace)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildPlain, executableIn, siteId)
import SwitchPrograms (
    ExpectedModule (expectedSites),
    Program (programDirectory, programModules),
    Site (siteChanges, siteDescription),
    SweptProgram (sweptModules, sweptProgram),
    activeLines,
    sweptPrograms,
 )
import System.Exit (ExitCode (ExitSuccess))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

sweepTests :: Harness -> TestTree
sweepTests harness = testGroup "sweeps" [neutralitySweep harness]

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

-- | The first site of the program that changes a printed line, whose activation the neutrality case checks.
controlSite :: SweptProgram -> Maybe Site
controlSite swept = find (not . null . siteChanges) (concatMap expectedSites (fold (sweptModules swept)))

-- | Observes a run of the executable that the workspace's build linked, with exactly this environment, under the comparison deadline.
observe :: Workspace -> [(String, String)] -> IO Observation
observe workspace = observeRun comparisonDeadline (executableIn workspace) []

-- | The observation of a run that prints these lines, each ended by a line feed, writes nothing to standard error, and exits successfully.
printing :: [String] -> Observation
printing printed = Finished ExitSuccess (Char8.pack (unlines printed)) ""
