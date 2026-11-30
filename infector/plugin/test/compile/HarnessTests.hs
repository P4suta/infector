{- | The tests that prove the harness itself with fixtures that never meet the plugin.
They pass whatever the plugin does, so a failure here means that no other result of this suite counts.
-}
module HarnessTests (harnessTests) where

import Harness.Session (
    CompileRequest (CompileRequest, requestOptimisation, requestOutput, requestOutputDirectory, requestPlugin, requestTargets, requestUnitId),
    Diagnostic (diagnosticCode, diagnosticKind, diagnosticLocation),
    Harness,
    Location (Location),
    MessageKind (ErrorMessage),
    Optimisation (O0),
    Output (Executable, NoLink),
    PluginUse (WithoutPlugin),
    compile,
 )
import Harness.Workspace (Workspace (workspaceOutput, workspaceRoot, workspaceUnitId), runExecutable, withWorkspace)
import Outcomes (assertCompiled, assertNotCompiled)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

harnessTests :: Harness -> TestTree
harnessTests harness =
    testGroup
        "harness"
        ([smokeTest harness optimisation | optimisation <- [minBound .. maxBound]] <> [canaryTest harness])

smokeTest :: Harness -> Optimisation -> TestTree
smokeTest harness optimisation =
    testCase ("compiles, links, and runs a fixture without the plugin at " <> show optimisation) . withWorkspace $ \workspace -> do
        let executable = workspaceRoot workspace </> "smoke"
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = optimisation
                    , requestPlugin = WithoutPlugin
                    , requestOutput = Executable executable
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = ["fixtures/harness/smoke/Main.hs"]
                    }
        assertCompiled result
        run <- runExecutable workspace executable []
        run @?= (ExitSuccess, "infector harness smoke\n", "")

-- | Proves that a test sees GHC's errors as values, with their codes and locations, and that a failed compilation reads as one.
canaryTest :: Harness -> TestTree
canaryTest harness =
    testCase "captures the type error of a fixture as an error with its code and location" . withWorkspace $ \workspace -> do
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = O0
                    , requestPlugin = WithoutPlugin
                    , requestOutput = NoLink
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = [mistyped]
                    }
        diagnostics <- assertNotCompiled result
        [(diagnosticCode diagnostic, diagnosticLocation diagnostic) | diagnostic <- diagnostics, diagnosticKind diagnostic == ErrorMessage]
            @?= [(Just "GHC-83865", Just (Location mistyped 4 12))]
  where
    mistyped :: FilePath
    mistyped = "fixtures/harness/canary/Mistyped.hs"
