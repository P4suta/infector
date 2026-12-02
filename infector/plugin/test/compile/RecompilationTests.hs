{- | Recompilation: the plugin's answer when GHC asks whether a module needs recompiling, and what a later session over an earlier session's output does.
GHC asks for the answer without naming a module.
A later session reuses the output directory, the unit id, and the copy of the forms program of an earlier session, at @-O0@.
A helper records each module whose type checking finishes, and it answers 'purePlugin', since a helper with GHC's default answer makes every module recompile.
-}
module RecompilationTests (recompilationTests) where

import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (sort)
import GHC (moduleNameString)
import GHC.Driver.Plugins (Plugin (pluginRecompile, typeCheckResultAction), PluginRecompile (ForceRecompile, MaybeRecompile, NoForceRecompile), defaultPlugin, purePlugin)
import GHC.Fingerprint (Fingerprint)
import GHC.Unit.Module.ModSummary (ms_mod_name)
import Harness.Session (CompileRequest, CompileResult, Harness, Optimisation (O0), PluginUse (WithHelper), compile, compileAgain)
import Harness.Workspace (Workspace (workspaceOutput), copyFixture, withWorkspace)
import Hedgehog (Gen, Property, PropertyT, evalIO, failure, footnote, forAll, property, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Plugin (plugin)
import Outcomes (assertCompiled)
import PluginSessions (SessionFile, assertOnlyManifests, manifestsBelow)
import SwitchBuilds (expectedModuleManifest, instrumentedRequest, programSession)
import SwitchPrograms (ExpectedModule, Program (programDirectory, programModules), SweptProgram (sweptModules, sweptProgram), forms, sweptPrograms)
import System.Directory (getModificationTime)
import System.FilePath (dropExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

recompilationTests :: Harness -> TestTree
recompilationTests harness =
    testGroup
        "recompilation"
        [ testProperty "answers MaybeRecompile with the same fingerprint for the same option" sameOption
        , testProperty "answers MaybeRecompile with different fingerprints for different options" differentOptions
        , testCase "type-checks no module in a later session with the same sources and session file, and every manifest keeps its bytes and time" (unchangedSession harness)
        ]

sameOption :: Property
sameOption = property $ do
    option <- forAll genOption
    first <- fingerprintFor option
    second <- fingerprintFor option
    first === second

differentOptions :: Property
differentOptions = property $ do
    option <- forAll genOption
    other <- forAll (Gen.filter (/= option) genOption)
    first <- fingerprintFor option
    second <- fingerprintFor other
    first /== second

-- | The fingerprint of the plugin's answer for this one option, which must be 'MaybeRecompile'.
fingerprintFor :: String -> PropertyT IO Fingerprint
fingerprintFor option = do
    answer <- evalIO (pluginRecompile plugin [option])
    case answer of
        MaybeRecompile fingerprint -> pure fingerprint
        ForceRecompile -> unexpected "ForceRecompile"
        NoForceRecompile -> unexpected "NoForceRecompile"
  where
    unexpected :: String -> PropertyT IO Fingerprint
    unexpected name = do
        footnote ("pluginRecompile answered " <> name <> " instead of MaybeRecompile for the option " <> show option)
        failure

-- | Mostly the characters of session paths, with any other character now and then.
genOption :: Gen String
genOption = Gen.string (Range.linear 0 64) (Gen.frequency [(8, Gen.alphaNum), (2, Gen.element "/-._ "), (1, Gen.unicode)])

{- | The first session type-checks every module and writes the manifests of the expected records.
The later session with the same sources and session file type-checks no module.
Each manifest then keeps its bytes and its modification time, so nothing wrote it again.
-}
unchangedSession :: Harness -> Assertion
unchangedSession harness = withWorkspace $ \workspace -> do
    program <- formsCopy workspace
    session <- programSession workspace program (programModules program)
    (result, first) <- typeChecking (compile harness) workspace program session
    first @?= everyModule
    assertOnlyManifests workspace result =<< traverse (expectedModuleManifest workspace session program) formsModules
    before <- manifestStates workspace
    (_, later) <- typeChecking (compileAgain harness) workspace program session
    later @?= []
    after <- manifestStates workspace
    after @?= before

-- | A copy of the forms program in the workspace, which a test may change.
formsCopy :: Workspace -> IO Program
formsCopy workspace = (\copy -> forms{programDirectory = copy}) <$> copyFixture workspace (programDirectory forms)

-- | The names of the modules of the forms program, in ascending order.
everyModule :: [String]
everyModule = sort (map dropExtension (programModules forms))

-- | What the manifest of each module of the forms program lists when every module is mutable.
formsModules :: [ExpectedModule]
formsModules = concat [modules | swept <- sweptPrograms, programDirectory (sweptProgram swept) == programDirectory forms, Just modules <- [sweptModules swept]]

{- | Runs a session over the program at @-O0@ with the plugin and this session file, through this compilation, and with the recording helper before the plugin.
The session must compile, and the result comes with the names of the modules whose type checking finished, in ascending order.
-}
typeChecking :: (CompileRequest -> IO CompileResult) -> Workspace -> Program -> SessionFile -> IO (CompileResult, [String])
typeChecking compiling workspace program session = do
    names <- newIORef []
    result <- compiling (instrumentedRequest (WithHelper (recordingTypeChecked names)) workspace O0 program session)
    assertCompiled result
    (result,) . sort <$> readIORef names

-- | A helper that records the name of each module whose type checking finishes, and that never makes GHC recompile a module.
recordingTypeChecked :: IORef [String] -> Plugin
recordingTypeChecked names =
    defaultPlugin
        { typeCheckResultAction = \_ summary env -> env <$ liftIO (atomicModifyIORef' names (\earlier -> (moduleNameString (ms_mod_name summary) : earlier, ())))
        , pluginRecompile = purePlugin
        }

-- | The path, the bytes, and the rendered modification time of each manifest below the workspace's output directory, in the order of 'manifestsBelow'.
manifestStates :: Workspace -> IO [(FilePath, ByteString, String)]
manifestStates workspace = do
    paths <- manifestsBelow (workspaceOutput workspace)
    traverse (\path -> (path,,) <$> ByteString.readFile path <*> (show <$> getModificationTime path)) paths
