{-# LANGUAGE OverloadedStrings #-}

{- | The trace files of the trace program: the reached set without an active mutant and the activation witness with one.
Each test compares the whole listing of a trace directory, the name and the bytes of each file, as the switch tests compare whole outputs.
Every test that expects no file also expects a file in the same session, so a plugin that writes nothing fails it.
-}
module TraceTests (traceTests) where

import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import SwitchBuilds (buildInstrumented, printing, runProgram)
import SwitchPrograms (
    Program (programBaseline),
    Site (siteOccurrence, siteVariant),
    Variant (MinusToPlus),
    activeLines,
    mutantIdFor,
    neverCalledMinus,
    traced,
    tracedBranch,
    tracedRepeated,
    tracedTaken,
 )
import System.Directory (createDirectory, listDirectory)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

traceTests :: Harness -> TestTree
traceTests harness =
    testGroup "trace files" $
        [reachedSetTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [witnessTest harness]
            <> [ inactiveTest harness "an active mutant whose site the run never reaches" (mutantIdFor MinusToPlus neverCalledMinus)
               , inactiveTest harness "an active id that no mutant has" (pure "0123456789abcdef")
               ]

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

{- | With an active mutant whose site the run evaluates, the run leaves that mutant's witness alone and shows its switch.
The run evaluates the guards of the other two sites as well, and they leave no file.
-}
witnessTest :: Harness -> TestTree
witnessTest harness =
    testCase "leaves the active mutant's witness alone, although the run evaluates other guards" . withWorkspace $ \workspace -> do
        buildTraced harness workspace O0
        directory <- traceDirectory workspace "witness"
        active <- siteId tracedTaken
        run <- runProgram workspace [("INFECTOR_ACTIVE", active), ("INFECTOR_TRACE", directory)]
        run @?= printing (activeLines traced tracedTaken)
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

-- | The listing that a run without an active mutant leaves: an empty file for each of the three sites that the program evaluates.
reachedSet :: IO [(FilePath, ByteString)]
reachedSet = emptyFiles <$> traverse siteId [tracedTaken, tracedBranch, tracedRepeated]

siteId :: Site -> IO String
siteId site = mutantIdFor (siteVariant site) (siteOccurrence site)

-- | The listing of a directory that holds an empty file named after each of these ids.
emptyFiles :: [String] -> [(FilePath, ByteString)]
emptyFiles ids = sort [(identity, ByteString.empty) | identity <- ids]

-- | A new empty directory with this name below the workspace root, for one run's trace files.
traceDirectory :: Workspace -> FilePath -> IO FilePath
traceDirectory workspace name = directory <$ createDirectory directory
  where
    directory :: FilePath
    directory = workspaceRoot workspace </> ("trace-" <> name)

-- | The name and the bytes of each file in the directory, in ascending order of the names.
listing :: FilePath -> IO [(FilePath, ByteString)]
listing directory = do
    names <- sort <$> listDirectory directory
    traverse (\name -> (name,) <$> ByteString.readFile (directory </> name)) names
