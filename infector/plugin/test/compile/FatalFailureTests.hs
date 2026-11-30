{-# LANGUAGE OverloadedStrings #-}

{- | The failures that stop the compilation, because the plugin can't read its instructions.
Each test expects a failed compilation, an error that starts with or contains @infector:@ and names the file at fault, and no manifest.
-}
module FatalFailureTests (fatalFailureTests) where

import Data.ByteString qualified as ByteString
import Data.List (isInfixOf)
import Harness.Session (Diagnostic (diagnosticKind, diagnosticText), Harness, MessageKind (ErrorMessage, FatalMessage), Optimisation (O0), compile)
import Harness.Workspace (Workspace (workspaceOutput, workspaceRoot), withWorkspace)
import Outcomes (assertNotCompiled)
import PluginSessions (manifestsBelow, plumbing, sessionFileBytes, sessionPath, withPlugin, writeSession)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

fatalFailureTests :: Harness -> TestTree
fatalFailureTests harness =
    testGroup
        "fatal failures"
        [ stops harness "when the plugin has no option" $ \_ -> pure ([], [])
        , stops harness "when the plugin has two options, each naming a valid session file" $ \workspace -> do
            first <- writeSession workspace ["Mutable.hs"]
            second <- writeSession workspace ["Mutable.hs", "src/Plumbing/Nested.hs"]
            pure ([sessionPath first, sessionPath second], [])
        , stops harness "when the session file doesn't exist, and names it" $ \workspace -> do
            let path = workspaceRoot workspace </> "absent" </> "session-0000000000000000.txt"
            pure ([path], [path])
        , stops harness "when the session file doesn't decode, and names it" $ \workspace -> do
            valid <- sessionFileBytes ["Mutable.hs"]
            rest <- maybe (assertFailure "a session file doesn't start with its header") pure (ByteString.stripPrefix "infector-session 1\n" valid)
            let path = workspaceRoot workspace </> "session-undecodable.txt"
            ByteString.writeFile path ("infector-session 2\n" <> rest)
            pure ([path], [path])
        ]

{- | Compiles @Mutable@ and @Consumer@ with the options that the workspace action returns.
The action also returns the texts that the error must contain besides @infector:@.
-}
stops :: Harness -> String -> (Workspace -> IO ([String], [String])) -> TestTree
stops harness description arrange =
    testCase ("stops the compilation " <> description) . withWorkspace $ \workspace -> do
        (options, named) <- arrange workspace
        result <- compile harness (withPlugin workspace O0 options [plumbing "Mutable.hs", plumbing "Consumer.hs"])
        diagnostics <- assertNotCompiled result
        assertErrorContaining ("infector:" : named) diagnostics
        manifests <- manifestsBelow (workspaceOutput workspace)
        manifests @?= []

-- | Expects one error or fatal message that contains every one of these texts.
assertErrorContaining :: [String] -> [Diagnostic] -> Assertion
assertErrorContaining needles diagnostics =
    assertBool
        ("expected an error that contains each of " <> show needles <> ", but the errors were " <> show errors)
        (any (\text -> all (`isInfixOf` text) needles) errors)
  where
    errors :: [String]
    errors = [diagnosticText diagnostic | diagnostic <- diagnostics, diagnosticKind diagnostic `elem` [ErrorMessage, FatalMessage]]
