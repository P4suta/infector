-- | Assertions on the outcome of a session, which every test makes before it looks at any file.
module Outcomes (
    assertCompiled,
    assertNotCompiled,
) where

import Harness.Session (CompileResult (resultOutcome), Diagnostic (diagnosticKind, diagnosticLocation, diagnosticText), Outcome (Compiled, NotCompiled))
import Test.Tasty.HUnit (Assertion, assertFailure)

assertCompiled :: CompileResult -> Assertion
assertCompiled result = case resultOutcome result of
    Compiled _ -> pure ()
    NotCompiled diagnostics -> assertFailure ("expected the session to compile, but it failed with these messages:\n" <> renderAll diagnostics)

-- | The messages of a session that failed, as the harness captured them.
assertNotCompiled :: CompileResult -> IO [Diagnostic]
assertNotCompiled result = case resultOutcome result of
    NotCompiled diagnostics -> pure diagnostics
    Compiled diagnostics -> assertFailure ("expected the session to fail, but it compiled with these messages:\n" <> renderAll diagnostics)

renderAll :: [Diagnostic] -> String
renderAll diagnostics
    | null diagnostics = "(none)"
    | otherwise = unlines [show (diagnosticKind diagnostic) <> " at " <> show (diagnosticLocation diagnostic) <> ": " <> diagnosticText diagnostic | diagnostic <- diagnostics]
