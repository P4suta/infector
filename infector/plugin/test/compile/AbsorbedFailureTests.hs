{-# LANGUAGE OverloadedStrings #-}

{- | Failures that the plugin absorbs while it inspects a mutable module: the module compiles unchanged, and its manifest records @internal-error@.
A helper plugin removes or changes a copy of the absorbed fixture's source file after GHC hashed it and before the plugin reads the file again.
In the third case, the test appends a comment that isn't UTF-8 before the session starts, and GHC 9.14.1 compiles such a comment.
-}
module AbsorbedFailureTests (absorbedFailureTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Kind (Type)
import GHC.Driver.Plugins (Plugin)
import Harness.Session (Harness, Optimisation, PluginUse (WithHelper, WithPlugin))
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
        [ absorbedTest harness optimisation description breakage
        | (description, breakage) <-
            [ ("when it can't read the source file again", afterHashing RemoveSource)
            , ("when the digest of the source file's bytes differs from the source hash", afterHashing (AppendToSource (Char8.pack "-- changed\n")))
            , ("when the source file isn't UTF-8 in a comment that GHC accepts", notUtf8)
            ]
        , optimisation <- [minBound .. maxBound]
        ]

-- | How a test breaks the source file of its copy of the fixture.
type Breakage :: Type
data Breakage = Breakage
    { breakBeforeSession :: FilePath -> IO ()
    -- ^ What the test does to the file before the session starts, so that the source hash covers the result.
    , registerPlugin :: Plugin -> [String] -> PluginUse
    -- ^ How the session registers the plugin, alone or after a helper that changes the file after GHC hashed it.
    }

-- | A helper changes the file after GHC hashed it, and the file stays as the fixture holds it before the session.
afterHashing :: SourceChange -> Breakage
afterHashing change = Breakage{breakBeforeSession = const (pure ()), registerPlugin = WithHelper (changingSource "Absorbed" change)}

-- | The test appends a line comment that holds the byte 0xFF, which no UTF-8 text holds, before the session starts.
notUtf8 :: Breakage
notUtf8 = Breakage{breakBeforeSession = \source -> ByteString.appendFile source (ByteString.pack [0x2D, 0x2D, 0x20, 0xFF, 0x0A]), registerPlugin = WithPlugin}

{- | The session compiles a copy of the absorbed fixture, whose source file the breakage changes, and the compilation succeeds.
The one manifest is to record @internal-error@ with the source hash of the bytes that GHC read, and the executable is to behave like the build without the plugin.
That includes a run with the id that the fixture's plus sign would have as a mutant.
-}
absorbedTest :: Harness -> Optimisation -> String -> Breakage -> TestTree
absorbedTest harness optimisation description breakage =
    testCase ("compiles the module unchanged and records internal-error " <> description <> ", at " <> show optimisation) . withWorkspace $ \plainWorkspace -> withWorkspace $ \workspace -> do
        buildPlain harness plainWorkspace optimisation absorbed
        copy <- copyFixture workspace (programDirectory absorbed)
        breakBeforeSession breakage (copy </> "Absorbed.hs")
        source <- ByteString.readFile (copy </> "Absorbed.hs")
        (result, session) <- buildWith (registerPlugin breakage) harness workspace optimisation absorbed{programDirectory = copy} ["Absorbed.hs"]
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
