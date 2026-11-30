{-# LANGUAGE OverloadedStrings #-}

-- | The plugin identifies a module by the real path of its source file, whatever spelling of that path reaches GHC.
module ModuleIdentityTests (moduleIdentityTests) where

import Data.ByteString qualified as ByteString
import Harness.Session (CompileResult (resultModules), CompiledModule (compiledName, compiledSource), Harness, Optimisation (O0), compile)
import Harness.Workspace (Workspace (workspaceRoot), copyFixture, withWorkspace)
import Outcomes (assertCompiled)
import PluginSessions (
    assertOnlyManifest,
    expectedManifest,
    manifestOf,
    noCandidates,
    plumbing,
    sessionPath,
    withPlugin,
    writeSession,
    writeSessionFile,
    writeSessionWithRoot,
 )
import System.Directory (canonicalizePath, createDirectoryLink, makeAbsolute)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

moduleIdentityTests :: Harness -> TestTree
moduleIdentityTests harness =
    testGroup
        "module identity"
        [ testCase "names a module in a subdirectory by its path relative to the session root with / separators" . withWorkspace $ \workspace -> do
            let target = plumbing "src/Plumbing/Nested.hs"
            session <- writeSession workspace ["src/Plumbing/Nested.hs"]
            result <- compile harness (withPlugin workspace O0 [sessionPath session] [target])
            assertCompiled result
            assertSource result "Plumbing.Nested" target
            assertOnlyManifest workspace result "Plumbing.Nested" =<< expectedManifest workspace session "Plumbing.Nested" "src/Plumbing/Nested.hs" "src/Plumbing/Nested.hs"
        , testCase "names a mutable file outside the session root by a path that climbs out of the root with .." . withWorkspace $ \workspace -> do
            let target = plumbing "Mutable.hs"
            session <- writeSessionWithRoot workspace "src" ["Mutable.hs"]
            result <- compile harness (withPlugin workspace O0 [sessionPath session] [target, plumbing "Consumer.hs"])
            assertCompiled result
            assertSource result "Mutable" target
            assertOnlyManifest workspace result "Mutable" =<< expectedManifest workspace session "Mutable" "Mutable.hs" "../Mutable.hs"
        , testCase "names a module of a fixture copy by its path relative to the copy, which is the session root" . withWorkspace $ \workspace -> do
            copy <- copyFixture workspace "fixtures/plumbing"
            let target = copy </> "Mutable.hs"
            source <- ByteString.readFile target
            session <- writeSessionFile workspace copy [target]
            result <- compile harness (withPlugin workspace O0 [sessionPath session] [target, copy </> "Consumer.hs"])
            assertCompiled result
            assertSource result "Mutable" target
            assertOnlyManifest workspace result "Mutable" =<< manifestOf workspace session "Mutable" source "Mutable.hs" noCandidates
        , recognises harness "a target path relative to the working directory" (\_ -> pure (plumbing "Mutable.hs"))
        , recognises harness "an absolute target path" (\_ -> makeAbsolute (plumbing "Mutable.hs"))
        , recognises harness "a symbolic link to its directory" $ \workspace -> do
            directory <- canonicalizePath (plumbing ".")
            let link = workspaceRoot workspace </> "linked"
            createDirectoryLink directory link
            pure (link </> "Mutable.hs")
        ]

{- | Compiles @Mutable@ through the target path that the workspace action returns, beside @Consumer@, with the mutable set that holds @Mutable@'s canonical path.
The test first expects GHC to hold that target path as the module's source path, and then expects the one manifest with the source path @Mutable.hs@.
-}
recognises :: Harness -> String -> (Workspace -> IO FilePath) -> TestTree
recognises harness description spell =
    testCase ("recognises the mutable file through " <> description) . withWorkspace $ \workspace -> do
        target <- spell workspace
        session <- writeSession workspace ["Mutable.hs"]
        result <- compile harness (withPlugin workspace O0 [sessionPath session] [target, plumbing "Consumer.hs"])
        assertCompiled result
        assertSource result "Mutable" target
        assertOnlyManifest workspace result "Mutable" =<< expectedManifest workspace session "Mutable" "Mutable.hs" "Mutable.hs"

-- | Expects that GHC holds this target path as the source path of the module with this name, so the plugin sees that spelling.
assertSource :: CompileResult -> String -> FilePath -> Assertion
assertSource result name target = [compiledSource compiled | compiled <- resultModules result, compiledName compiled == name] @?= [Just target]
