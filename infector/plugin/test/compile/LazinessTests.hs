{- | Laziness and the witness that precedes the mutant's effect, with the laziness program.
Its plus sign ignores the operand @undefined@, and its mutant forces that operand.
-}
module LazinessTests (lazinessTests) where

import Data.List (isInfixOf)
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildPlain, emptyFiles, listing, printing, runProgram, siteId, traceDirectory)
import SwitchPrograms (Program (programBaseline), ignoringSite, laziness)
import System.Exit (ExitCode (ExitSuccess))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

lazinessTests :: Harness -> TestTree
lazinessTests harness = testGroup "laziness" ([lazinessTest harness optimisation | optimisation <- [minBound .. maxBound]] <> [witnessFirstTest harness])

{- | Without variables, the instrumented program prints what the program built without the plugin prints, so the switch forces no operand.
The control is the run with the mutant active in the same build, which fails on @undefined@.
-}
lazinessTest :: Harness -> Optimisation -> TestTree
lazinessTest harness optimisation =
    testCase ("leaves an operand that the operator ignores unevaluated without variables, while the mutant forces it, at " <> show optimisation)
        . withWorkspace
        $ \plainWorkspace -> withWorkspace $ \workspace -> do
            buildPlain harness plainWorkspace optimisation laziness
            _ <- buildInstrumented harness workspace optimisation laziness ["Lazy.hs"]
            plain <- runProgram plainWorkspace []
            plain @?= printing (programBaseline laziness)
            instrumented <- runProgram workspace []
            instrumented @?= plain
            mutant <- siteId ignoringSite
            (code, _, errors) <- runProgram workspace (activeEnvironment mutant)
            assertBool ("expected the mutant to fail the run, but it exited with " <> show code) (code /= ExitSuccess)
            assertBool ("expected standard error to name undefined, but it holds: " <> errors) ("undefined" `isInfixOf` errors)

{- | The witness precedes the effect: the guard creates its file before the mutated operator runs.
A mutant that fails the process on the operand @undefined@ thus still leaves its file in the trace directory.
-}
witnessFirstTest :: Harness -> TestTree
witnessFirstTest harness =
    testCase "leaves the witness of a mutant that fails the run, because the witness precedes the effect" . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace O0 laziness ["Lazy.hs"]
        directory <- traceDirectory workspace "witness"
        mutant <- siteId ignoringSite
        (code, _, errors) <- runProgram workspace [("INFECTOR_ACTIVE", mutant), ("INFECTOR_TRACE", directory)]
        assertBool ("expected the mutant to fail the run, but it exited with " <> show code) (code /= ExitSuccess)
        assertBool ("expected standard error to name undefined, but it holds: " <> errors) ("undefined" `isInfixOf` errors)
        files <- listing directory
        files @?= emptyFiles [mutant]
