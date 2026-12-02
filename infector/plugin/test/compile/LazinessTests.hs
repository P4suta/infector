{- | The witness that precedes the mutant's effect, with the laziness program.
Its plus sign ignores the operand @undefined@, and its mutant forces that operand.
The sweeps cover the program's runs through its report, and this test sets @FIXTURE_UNCAUGHT@ so that the mutant's exception ends the run.
-}
module LazinessTests (lazinessTests) where

import Data.List (isInfixOf)
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import SwitchBuilds (buildInstrumented, emptyFiles, listing, runProgram, siteId, traceDirectory)
import SwitchPrograms (ignoringSite, laziness)
import System.Exit (ExitCode (ExitSuccess))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

lazinessTests :: Harness -> TestTree
lazinessTests harness = testGroup "laziness" [witnessFirstTest harness]

{- | The witness precedes the effect: the guard creates its file before the mutated operator runs.
A mutant that fails the process on the operand @undefined@ thus still leaves its file in the trace directory.
-}
witnessFirstTest :: Harness -> TestTree
witnessFirstTest harness =
    testCase "leaves the witness of a mutant that fails the run, because the witness precedes the effect" . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace O0 laziness ["Lazy.hs"]
        directory <- traceDirectory workspace "witness"
        mutant <- siteId ignoringSite
        (code, _, errors) <- runProgram workspace [("INFECTOR_ACTIVE", mutant), ("INFECTOR_TRACE", directory), ("FIXTURE_UNCAUGHT", "1")]
        assertBool ("expected the mutant to fail the run, but it exited with " <> show code) (code /= ExitSuccess)
        assertBool ("expected standard error to name undefined, but it holds: " <> errors) ("undefined" `isInfixOf` errors)
        files <- listing directory
        files @?= emptyFiles [mutant]
