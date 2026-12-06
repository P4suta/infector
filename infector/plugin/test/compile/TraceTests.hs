{-# LANGUAGE OverloadedStrings #-}

{- | The trace files of the trace program: the reached set without an active mutant and the activation witness with one.
Each test compares the whole listing of a trace directory, the name and the bytes of each file, as the switch tests compare whole outputs.
Every test that expects no file also expects a file in the same session, so a plugin that writes nothing fails it.
-}
module TraceTests (traceTests) where

import Control.Monad (forM_, void)
import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import SwitchBuilds (buildInstrumented, emptyFiles, listing, printing, runProgram, siteId, traceDirectory)
import SwitchPrograms (
    Program (programBaseline),
    Variant (MinusToPlus),
    activeLines,
    mutantIdFor,
    neverCalledMinus,
    traced,
    tracedBoundary,
    tracedBranch,
    tracedCondition,
    tracedOpposite,
    tracedRepeated,
    tracedTaken,
 )
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

traceTests :: Harness -> TestTree
traceTests harness =
    testGroup "trace files" $
        [reachedSetTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [witnessTest harness]
            <> [ inactiveTest harness "an active mutant whose site the run never reaches" (mutantIdFor MinusToPlus neverCalledMinus)
               , inactiveTest harness "an active id that no mutant has" (pure "0123456789abcdef")
               ]
            <> [emptyActiveTest harness, emptyTraceTest harness, missingDirectoryTest harness, onceOnlyTest harness]
            <> [overlappingWritersTest harness optimisation | optimisation <- [minBound .. maxBound]]

overlappingWritersTest :: Harness -> Optimisation -> TestTree
overlappingWritersTest harness optimisation =
    testCase ("records a shared trace marker while another thread holds it open at " <> show optimisation) . withWorkspace $ \workspace -> do
        buildTraced harness workspace optimisation
        identifier <- siteId tracedTaken
        let check name selection expectedOutput expectedFiles = do
                directory <- traceDirectory workspace name
                let environment = ("INFECTOR_TRACE", directory) : ("FIXTURE_HELD", directory </> identifier) : selection
                runProgram workspace environment >>= (@?= printing expectedOutput)
                listing directory >>= (@?= expectedFiles)
        reached <- reachedSet
        check "baseline" [] (programBaseline traced) reached
        check "active" [("INFECTOR_ACTIVE", identifier)] (activeLines traced tracedTaken) (emptyFiles [identifier])

{- | A guard evaluates at most once per process, so a file that the run removes after the guard's first evaluation never comes back.
@FIXTURE_REMOVE@ names the file of the repeated site, and the program removes that file between the site's first call and its thousand further calls.
The other evaluated guards keep their files.
-}
onceOnlyTest :: Harness -> TestTree
onceOnlyTest harness =
    testCase "creates the file of a site that the run evaluates many times once, so a removed file stays removed" . withWorkspace $ \workspace -> do
        buildTraced harness workspace O0
        directory <- traceDirectory workspace "once"
        repeatedId <- siteId tracedRepeated
        run <- runProgram workspace [("INFECTOR_TRACE", directory), ("FIXTURE_REMOVE", directory </> repeatedId)]
        run @?= printing (programBaseline traced)
        others <- emptyFiles <$> traverse siteId [tracedTaken, tracedBranch, tracedCondition, tracedBoundary, tracedOpposite]
        files <- listing directory
        files @?= others

{- | A guard that can't create its file raises, so a run whose trace directory doesn't exist fails and names the directory on standard error.
The test doesn't pin the exception's wording beyond the path.
-}
missingDirectoryTest :: Harness -> TestTree
missingDirectoryTest harness =
    testCase "fails the run and names the path when the trace directory doesn't exist" . withWorkspace $ \workspace -> do
        buildTraced harness workspace O0
        let missing = workspaceRoot workspace </> "missing"
        (code, _, errors) <- runProgram workspace [("INFECTOR_TRACE", missing)]
        assertBool ("expected the run to fail, but it exited with " <> show code) (code /= ExitSuccess)
        assertBool ("expected standard error to name " <> missing <> ", but it holds: " <> errors) (missing `isInfixOf` errors)

{- | An empty @INFECTOR_ACTIVE@ counts as an absent one, so the run leaves the same listing as a run without the variable.
Both listings are the reached set.
-}
emptyActiveTest :: Harness -> TestTree
emptyActiveTest harness =
    testCase "leaves the same files with an empty INFECTOR_ACTIVE as without one, the reached set" . withWorkspace $ \workspace -> do
        buildTraced harness workspace O0
        empty <- traceDirectory workspace "empty-active"
        absent <- traceDirectory workspace "absent-active"
        withEmpty <- runProgram workspace [("INFECTOR_ACTIVE", ""), ("INFECTOR_TRACE", empty)]
        withEmpty @?= printing (programBaseline traced)
        withoutVariable <- runProgram workspace [("INFECTOR_TRACE", absent)]
        withoutVariable @?= printing (programBaseline traced)
        emptyFilesListed <- listing empty
        absentFilesListed <- listing absent
        emptyFilesListed @?= absentFilesListed
        reached <- reachedSet
        emptyFilesListed @?= reached

{- | An empty @INFECTOR_TRACE@ counts as an absent one, so the run prints its baseline and succeeds without a trace directory.
The same build then leaves the reached set in a directory that @INFECTOR_TRACE@ names.
-}
emptyTraceTest :: Harness -> TestTree
emptyTraceTest harness =
    testCase "has no effect with an empty INFECTOR_TRACE, while the same build leaves the reached set with a directory" . withWorkspace $ \workspace -> do
        buildTraced harness workspace O0
        run <- runProgram workspace [("INFECTOR_TRACE", "")]
        run @?= printing (programBaseline traced)
        directory <- traceDirectory workspace "reached"
        baseline <- runProgram workspace [("INFECTOR_TRACE", directory)]
        baseline @?= printing (programBaseline traced)
        reached <- reachedSet
        files <- listing directory
        files @?= reached

{- | A run with this id in @INFECTOR_ACTIVE@ prints its baseline and leaves an empty trace directory.
The same build then leaves the reached set in another directory without an active mutant.
-}
inactiveTest :: Harness -> String -> IO String -> TestTree
inactiveTest harness description active =
    testCase ("leaves no file for " <> description <> ", while the same build leaves the reached set without one") . withWorkspace $ \workspace -> do
        buildTraced harness workspace O0
        inactive <- traceDirectory workspace "inactive"
        identity <- active
        run <- runProgram workspace [("INFECTOR_ACTIVE", identity), ("INFECTOR_TRACE", inactive)]
        run @?= printing (programBaseline traced)
        none <- listing inactive
        none @?= []
        directory <- traceDirectory workspace "reached"
        baseline <- runProgram workspace [("INFECTOR_TRACE", directory)]
        baseline @?= printing (programBaseline traced)
        reached <- reachedSet
        files <- listing directory
        files @?= reached

{- | An active site writes its own witness, including when a sibling replacement shares the site.
The observed program output identifies the selected replacement.
-}
witnessTest :: Harness -> TestTree
witnessTest harness =
    testCase "leaves the active mutant's witness alone, although the run evaluates other guards" . withWorkspace $ \workspace -> do
        buildTraced harness workspace O0
        forM_ [tracedTaken, tracedBoundary, tracedOpposite] $ \site -> do
            active <- siteId site
            directory <- traceDirectory workspace active
            run <- runProgram workspace [("INFECTOR_ACTIVE", active), ("INFECTOR_TRACE", directory)]
            run @?= printing (activeLines traced site)
            files <- listing directory
            files @?= emptyFiles [active]

{- | Without an active mutant, the run leaves an empty file for each site that it evaluates and for no other site.
The branch that the run doesn't take and the function that it never calls leave no file.
-}
reachedSetTest :: Harness -> Optimisation -> TestTree
reachedSetTest harness optimisation =
    testCase ("leaves exactly the files of the evaluated sites without an active mutant, at " <> show optimisation) . withWorkspace $ \workspace -> do
        buildTraced harness workspace optimisation
        directory <- traceDirectory workspace "reached"
        run <- runProgram workspace [("INFECTOR_TRACE", directory)]
        run @?= printing (programBaseline traced)
        reached <- reachedSet
        files <- listing directory
        files @?= reached

-- | Compiles the trace program with its module of sites as the only mutable file.
buildTraced :: Harness -> Workspace -> Optimisation -> IO ()
buildTraced harness workspace optimisation = void (buildInstrumented harness workspace optimisation traced ["Traced.hs"])

-- | A baseline writes one empty file per evaluated mutant ID.
reachedSet :: IO [(FilePath, ByteString)]
reachedSet = emptyFiles <$> traverse siteId [tracedTaken, tracedBranch, tracedCondition, tracedBoundary, tracedOpposite, tracedRepeated]
