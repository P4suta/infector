{- | The tests that prove the harness itself with fixtures that never meet the plugin.
They pass whatever the plugin does, so a failure here means that no other result of this suite counts.
-}
module HarnessTests (harnessTests) where

import Harness.Session (
    CompileRequest (CompileRequest, requestOptimisation, requestOutput, requestOutputDirectory, requestPlugin, requestTargets, requestUnitId),
    Harness,
    Optimisation,
    Output (Executable),
    PluginUse (WithoutPlugin),
    compile,
 )
import Harness.Workspace (Workspace (workspaceOutput, workspaceRoot, workspaceUnitId), runExecutable, withWorkspace)
import Outcomes (assertCompiled)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

harnessTests :: Harness -> TestTree
harnessTests harness =
    testGroup
        "harness"
        [smokeTest harness optimisation | optimisation <- [minBound .. maxBound]]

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
