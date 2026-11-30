{-# LANGUAGE OverloadedStrings #-}

-- | The manifest that the plugin writes for a mutable module, and only for one.
module ManifestTests (manifestTests) where

import Data.List (sort)
import Harness.Session (CompileRequest (requestPlugin), Harness, Optimisation (O0), PluginUse (WithoutPlugin), compile)
import Harness.Workspace (Workspace (workspaceOutput), withWorkspace)
import Outcomes (assertCompiled)
import PluginSessions (
    assertOnlyManifest,
    expectedManifest,
    filesBelow,
    interfaceOf,
    manifestSuffix,
    plumbing,
    sessionPath,
    withPlugin,
    writeSession,
 )
import System.Directory (doesFileExist)
import System.FilePath (makeRelative)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

manifestTests :: Harness -> TestTree
manifestTests harness =
    testGroup
        "manifest"
        ([mutableModuleTest harness optimisation | optimisation <- [minBound .. maxBound]] <> [atomicWriteTest harness])

{- | Two modules compile, and only the one in the session's mutable set gets a manifest.
The other module's interface file proves that the session compiled it.
-}
mutableModuleTest :: Harness -> Optimisation -> TestTree
mutableModuleTest harness optimisation =
    testCase ("writes one manifest, beside the interface of the mutable module, and none for the other module at " <> show optimisation) . withWorkspace $ \workspace -> do
        session <- writeSession workspace ["Mutable.hs"]
        result <- compile harness (withPlugin workspace optimisation [sessionPath session] [plumbing "Mutable.hs", plumbing "Consumer.hs"])
        assertCompiled result
        consumerInterface <- interfaceOf result "Consumer"
        hasConsumerInterface <- doesFileExist consumerInterface
        assertBool ("the session wrote no interface file at " <> consumerInterface) hasConsumerInterface
        assertOnlyManifest workspace result "Mutable" =<< expectedManifest workspace session "Mutable" "Mutable.hs" "Mutable.hs"

{- | The output directory of a session with the plugin holds what the same session without the plugin writes, plus the manifest and nothing else.
A temporary file that the manifest's write left behind would be one more file.
-}
atomicWriteTest :: Harness -> TestTree
atomicWriteTest harness =
    testCase "leaves the manifest and no temporary file of its write beside GHC's own outputs" . withWorkspace $ \plainWorkspace -> withWorkspace $ \workspace -> do
        let targets = [plumbing "Mutable.hs", plumbing "Consumer.hs"]
        plain <- compile harness (withPlugin plainWorkspace O0 [] targets){requestPlugin = WithoutPlugin}
        assertCompiled plain
        ghcOutputs <- relativeFilesBelow (workspaceOutput plainWorkspace)
        session <- writeSession workspace ["Mutable.hs"]
        result <- compile harness (withPlugin workspace O0 [sessionPath session] targets)
        assertCompiled result
        outputs <- relativeFilesBelow (workspaceOutput workspace)
        outputs @?= sort (("Mutable.hi" <> manifestSuffix) : ghcOutputs)
  where
    relativeFilesBelow :: FilePath -> IO [FilePath]
    relativeFilesBelow directory = map (makeRelative directory) <$> filesBelow directory
