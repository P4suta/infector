{-# LANGUAGE OverloadedStrings #-}

-- | The manifest that the plugin writes for a mutable module, and only for one.
module ManifestTests (manifestTests) where

import Harness.Session (Harness, Optimisation, compile)
import Harness.Workspace (withWorkspace)
import Outcomes (assertCompiled)
import PluginSessions (assertOnlyManifest, expectedManifest, interfaceOf, plumbing, sessionPath, withPlugin, writeSession)
import System.Directory (doesFileExist)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

manifestTests :: Harness -> TestTree
manifestTests harness =
    testGroup
        "manifest"
        [mutableModuleTest harness optimisation | optimisation <- [minBound .. maxBound]]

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
        assertOnlyManifest workspace result "Mutable" =<< expectedManifest workspace session "Mutable" "Mutable.hs"
