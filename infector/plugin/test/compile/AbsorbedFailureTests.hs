{-# LANGUAGE OverloadedStrings #-}

{- | Failures that the plugin absorbs while it inspects a mutable module: the module compiles unchanged, and its manifest records @internal-error@.
A helper plugin removes or changes a copy of the absorbed fixture's source file after GHC hashed it and before the plugin reads the file again.
In the third case, the test appends a comment that isn't UTF-8 before the session starts, and GHC 9.14.1 compiles such a comment.
-}
module AbsorbedFailureTests (absorbedFailureTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.Kind (Type)
import GHC.Driver.Plugins (Plugin)
import Harness.Observation (Observation, comparisonDeadline, firstDifference, observeRun)
import Harness.Session (Harness, Optimisation, PluginUse (WithHelper, WithPlugin))
import Harness.SourceChange (SourceChange (AppendToSource, RemoveSource), changingSource)
import Harness.Workspace (Workspace (workspaceOutput), copyFixture, withWorkspace)
import Infector.Protocol.Manifest (ModuleOutcome (InternalError))
import PluginSessions (interfaceOf, manifestOf, manifestSuffix, manifestsBelow)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildPlain, buildWith, executableIn)
import SwitchPrograms (
    Occurrence,
    Program (programDirectory),
    Site (siteOccurrence),
    Variant (PlusToMinus),
    absorbed,
    absorbedSite,
    mutantIdFor,
    unrepresentable,
    zeroLineNeighbours,
 )
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

absorbedFailureTests :: Harness -> TestTree
absorbedFailureTests harness =
    testGroup "absorbed failures" $
        [ absorbedTest harness optimisation description breakage
        | (description, breakage) <-
            [ ("when it can't read the source file again", afterHashing RemoveSource)
            , ("when the digest of the source file's bytes differs from the source hash", afterHashing (AppendToSource (Char8.pack "-- changed\n")))
            , ("when the source file isn't UTF-8 in a comment that GHC accepts", notUtf8)
            ]
        , optimisation <- [minBound .. maxBound]
        ]
            <> [unrepresentableTest harness optimisation | optimisation <- [minBound .. maxBound]]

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
        assertPlainBehaviour plainWorkspace workspace [siteOccurrence absorbedSite]

{- | The session compiles the program whose middle plus sign GHC reports at line 0, which no source span can hold, and the compilation succeeds.
The plugin meets that candidate after it has switched an acceptable one, before or after it, in either order of the traversal.
The one manifest is to record @internal-error@, and the executable is to behave like the build without the plugin.
That includes runs with the ids that the two acceptable plus signs would have as mutants, so the plugin drops the switches that it made before the failure.
-}
unrepresentableTest :: Harness -> Optimisation -> TestTree
unrepresentableTest harness optimisation =
    testCase ("compiles the module unchanged and records internal-error when a later span holds line 0, at " <> show optimisation) . withWorkspace $ \plainWorkspace -> withWorkspace $ \workspace -> do
        buildPlain harness plainWorkspace optimisation unrepresentable
        source <- ByteString.readFile (programDirectory unrepresentable </> "ZeroLine.hs")
        (result, session) <- buildInstrumented harness workspace optimisation unrepresentable ["ZeroLine.hs"]
        interface <- interfaceOf result "ZeroLine"
        manifests <- manifestsBelow (workspaceOutput workspace)
        manifests @?= [interface <> manifestSuffix]
        written <- ByteString.readFile (interface <> manifestSuffix)
        expected <- manifestOf workspace session "ZeroLine" source "ZeroLine.hs" (InternalError "")
        assertInternalError expected written
        assertPlainBehaviour plainWorkspace workspace zeroLineNeighbours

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

{- | Expects the oracle to find no difference between the run of the plain executable and each run of the instrumented one.
The instrumented executable runs without a variable and with each id that a plus-to-minus mutant would have at these plus signs.
-}
assertPlainBehaviour :: Workspace -> Workspace -> [Occurrence] -> Assertion
assertPlainBehaviour plainWorkspace workspace occurrences = do
    plain <- observe plainWorkspace []
    instrumented <- observe workspace []
    assertEqual "the first difference of the plain run and the instrumented run" Nothing (firstDifference plain instrumented)
    for_ occurrences $ \occurrence -> do
        mutant <- mutantIdFor PlusToMinus occurrence
        active <- observe workspace (activeEnvironment mutant)
        assertEqual ("the first difference of the plain run and the run with the id of the plus sign at " <> show occurrence) Nothing (firstDifference plain active)
  where
    observe :: Workspace -> [(String, String)] -> IO Observation
    observe built = observeRun comparisonDeadline (executableIn built) []
