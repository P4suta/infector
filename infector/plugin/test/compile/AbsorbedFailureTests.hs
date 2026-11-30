{-# LANGUAGE OverloadedStrings #-}

{- | Failures that the plugin absorbs while it inspects a mutable module: the module compiles unchanged, and its manifest records @internal-error@.
A helper plugin removes or changes a copy of the absorbed fixture's source file after GHC hashed it and before the plugin reads the file again.
-}
module AbsorbedFailureTests (absorbedFailureTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Harness.Session (Harness, Optimisation (O0), PluginUse (WithHelper))
import Harness.SourceChange (SourceChange (AppendToSource, RemoveSource), changingSource)
import Harness.Workspace (Workspace (workspaceOutput), copyFixture, withWorkspace)
import Infector.Protocol.Manifest (ModuleOutcome (InternalError))
import PluginSessions (interfaceOf, manifestOf, manifestSuffix, manifestsBelow)
import SwitchBuilds (activeEnvironment, buildPlain, buildWith, runProgram)
import SwitchPrograms (Program (programDirectory), Site (siteOccurrence, siteVariant), absorbed, absorbedSite, mutantIdFor)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

absorbedFailureTests :: Harness -> TestTree
absorbedFailureTests harness =
    testGroup
        "absorbed failures"
        [ absorbedTest harness "when it can't read the source file again" RemoveSource
        , absorbedTest harness "when the digest of the source file's bytes differs from the source hash" (AppendToSource (Char8.pack "-- changed\n"))
        ]

{- | The session compiles a copy of the absorbed fixture, whose source file the helper changes, and the compilation succeeds.
The one manifest is to record @internal-error@ with the source hash of the original bytes, and the executable is to behave like the build without the plugin.
That includes a run with the id that the fixture's plus sign would have as a mutant.
-}
absorbedTest :: Harness -> String -> SourceChange -> TestTree
absorbedTest harness description change =
    testCase ("compiles the module unchanged and records internal-error " <> description) . withWorkspace $ \plainWorkspace -> withWorkspace $ \workspace -> do
        buildPlain harness plainWorkspace O0 absorbed
        copy <- copyFixture workspace (programDirectory absorbed)
        source <- ByteString.readFile (copy </> "Absorbed.hs")
        (result, session) <- buildWith (WithHelper (changingSource "Absorbed" change)) harness workspace O0 absorbed{programDirectory = copy} ["Absorbed.hs"]
        interface <- interfaceOf result "Absorbed"
        manifests <- manifestsBelow (workspaceOutput workspace)
        manifests @?= [interface <> manifestSuffix]
        written <- ByteString.readFile (interface <> manifestSuffix)
        expected <- manifestOf workspace session "Absorbed" source "Absorbed.hs" (InternalError "")
        assertInternalError expected written
        assertPlainBehaviour plainWorkspace workspace

{- | Expects the written manifest to equal the expected one, which has an empty detail, in every byte outside the detail's value.
The detail must be nonempty and fit on its line, because it renders the exception, whose wording the contract doesn't fix.
The comparison thus covers the schema, the plugin, the session, the unit, the module, the source path and hash, the status, and the absence of every collection.
-}
assertInternalError :: ByteString -> ByteString -> Assertion
assertInternalError expected written = do
    opening <- maybe (assertFailure "the expected manifest doesn't end with an empty detail") pure (ByteString.stripSuffix closing expected)
    ByteString.take (ByteString.length opening) written @?= opening
    ByteString.drop (ByteString.length written - ByteString.length closing) written @?= closing
    let detail = ByteString.drop (ByteString.length opening) (ByteString.take (ByteString.length written - ByteString.length closing) written)
    assertBool ("expected a nonempty detail on one line, but the detail is " <> show detail) (not (ByteString.null detail) && ByteString.notElem 0x0A detail)
  where
    closing :: ByteString
    closing = "\x22\n}\n"

-- | Expects the instrumented executable to print what the plain one prints, without a variable and with the fixture's would-be mutant id.
assertPlainBehaviour :: Workspace -> Workspace -> Assertion
assertPlainBehaviour plainWorkspace workspace = do
    plain <- runProgram plainWorkspace []
    instrumented <- runProgram workspace []
    instrumented @?= plain
    mutant <- mutantIdFor (siteVariant absorbedSite) (siteOccurrence absorbedSite)
    active <- runProgram workspace (activeEnvironment mutant)
    active @?= plain
