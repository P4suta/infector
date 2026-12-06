{-# LANGUAGE OverloadedStrings #-}

{- | Recompilation: the plugin's answer when GHC asks whether a module needs recompiling, and what a later session over an earlier session's output does.
GHC asks for the answer without naming a module.
A later session reuses the output directory, the unit id, and the copy of the forms program of an earlier session, at @-O0@.
A helper records each module whose type checking finishes, and it answers 'purePlugin', since a helper with GHC's default answer makes every module recompile.
The tests don't claim that a later session removes the manifest of a module that left the mutable set.
Such a manifest stays on disk, and the command-line tool ignores it, as it ignores every manifest that isn't current.
-}
module RecompilationTests (recompilationTests) where

import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty ((:|)))
import GHC (moduleNameString)
import GHC.Driver.Plugins (Plugin (pluginRecompile, typeCheckResultAction), PluginRecompile (ForceRecompile, MaybeRecompile, NoForceRecompile), defaultPlugin, purePlugin)
import GHC.Fingerprint (Fingerprint)
import GHC.Unit.Module.ModSummary (ms_mod_name)
import Harness.Session (CompileRequest, CompileResult, Harness, Optimisation (O0), PluginUse (WithHelper), compile, compileAgain)
import Harness.Workspace (Workspace (workspaceOutput), copyFixture, withWorkspace)
import Hedgehog (Gen, Property, PropertyT, evalIO, failure, footnote, forAll, property, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Ghc.Catalog (productCatalog)
import Infector.Ghc.Plugin (mkModulePlugin)
import Infector.Plugin (identity, plugin)
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (PluginIdentity (pluginBuild))
import Outcomes (assertCompiled)
import PluginSessions (SessionFile (sessionPath), assertOnlyManifests, interfaceOf, manifestSuffix, manifestsBelow)
import SwitchBuilds (Compilation (WithObserver), expectedModuleManifest, instrumentedRequest, programSession)
import SwitchPrograms (
    ExpectedModule (ExpectedModule),
    Program (programDirectory, programModules),
    Site (Site),
    SweptProgram (sweptModules, sweptProgram),
    Variant (MinusToPlus),
    forms,
    operatorAt,
    sweptPrograms,
 )
import System.Directory (getModificationTime)
import System.FilePath (dropExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

recompilationTests :: Harness -> TestTree
recompilationTests harness =
    testGroup
        "recompilation"
        [ testProperty "answers MaybeRecompile with the same fingerprint for the same option" sameOption
        , testProperty "answers MaybeRecompile with different fingerprints for different options" differentOptions
        , testCase "type-checks no module in a later session with the same sources and session file, and every manifest keeps its bytes and time" (unchangedSession harness)
        , testCase "type-checks every module in a later session whose session file names another mutable set, and the manifests show that session" (otherMutableSet harness)
        , testCase "type-checks a changed module alone in a later session, whose manifest shows its new hash and mutant, while the others keep theirs" (changedSource harness)
        , testCase "type-checks every module in a later session with another build of the plugin and the same session file" (otherBuild harness)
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
genOption = Gen.string (Range.linear 0 64) (Gen.frequency [(8, Gen.alphaNum), (2, Gen.element ("/-._ " :: String)), (1, Gen.unicode)])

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
    assertOnlyManifests workspace result =<< traverse (expectedModuleManifest WithObserver workspace session program) formsModules
    before <- manifestStates workspace
    (_, later) <- typeChecking (compileAgain harness) workspace program session
    later @?= []
    after <- manifestStates workspace
    after @?= before

{- | The first session makes @Forms.hs@ mutable alone, and the later session's file names every module.
That file's name thus holds another digest, and so does the option that the plugin gets.
The later session type-checks every module.
Its manifests are those of the expected records under its own session, the modules outside the first set included.
-}
otherMutableSet :: Harness -> Assertion
otherMutableSet harness = withWorkspace $ \workspace -> do
    program <- formsCopy workspace
    alone <- programSession workspace program ["Forms.hs"]
    (_, first) <- typeChecking (compile harness) workspace program alone
    first @?= everyModule
    every <- programSession workspace program (programModules program)
    assertBool "the two session files share a path" (sessionPath alone /= sessionPath every)
    (result, later) <- typeChecking (compileAgain harness) workspace program every
    later @?= everyModule
    assertOnlyManifests workspace result =<< traverse (expectedModuleManifest WithObserver workspace every program) formsModules

{- | After the first session, the test puts a minus sign in place of the plus sign of @Monomorphic.hs@, which keeps the module's interface at @-O0@.
The later session with the same session file type-checks that module alone.
Its manifest holds the module's new source hash and the minus sign's mutant.
Every other manifest keeps its bytes and its modification time.
-}
changedSource :: Harness -> Assertion
changedSource harness = withWorkspace $ \workspace -> do
    program <- formsCopy workspace
    session <- programSession workspace program (programModules program)
    (_, first) <- typeChecking (compile harness) workspace program session
    first @?= everyModule
    before <- manifestStates workspace
    let source = programDirectory program </> "Monomorphic.hs"
    (prefix, rest) <- ByteString.breakSubstring plusUse <$> ByteString.readFile source
    assertBool ("Monomorphic.hs holds no " <> show plusUse) (not (ByteString.null rest))
    ByteString.writeFile source (prefix <> minusUse <> ByteString.drop (ByteString.length plusUse) rest)
    (result, later) <- typeChecking (compileAgain harness) workspace program session
    later @?= ["Monomorphic"]
    changed <- (<> manifestSuffix) <$> interfaceOf result "Monomorphic"
    after <- manifestStates workspace
    [state | state@(path, _, _) <- after, path /= changed] @?= [state | state@(path, _, _) <- before, path /= changed]
    (_, expected) <- expectedModuleManifest WithObserver workspace session program (ExpectedModule "Monomorphic.hs" [minusSite] [])
    written <- ByteString.readFile changed
    written @?= expected
  where
    plusUse, minusUse :: ByteString
    plusUse = "b + offset"
    minusUse = "b - offset"

    minusSite :: Site
    minusSite = Site "the minus sign in place of the plus sign" MinusToPlus (operatorAt "Monomorphic.hs" MinusToPlus 8 17) ("offsetStep" :| ["shift"]) []

{- | The first session runs the product's plugin, and the later session runs the plugin of another build identity with the same session file.
The later session type-checks every module, since the plugin's fingerprint covers its build.
-}
otherBuild :: Harness -> Assertion
otherBuild harness = withWorkspace $ \workspace -> do
    program <- formsCopy workspace
    session <- programSession workspace program (programModules program)
    (_, first) <- typeChecking (compile harness) workspace program session
    first @?= everyModule
    assertBool "the other build has the product's build digest" (pluginBuild otherIdentity /= pluginBuild identity)
    (_, later) <- typeCheckingWith (mkModulePlugin productCatalog otherIdentity) (compileAgain harness) workspace program session
    later @?= everyModule
  where
    otherIdentity :: PluginIdentity
    otherIdentity = identity{pluginBuild = digestOf "another build of the plugin"}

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
typeChecking = typeCheckingWith plugin

-- | 'typeChecking' with this plugin in place of the product's plugin.
typeCheckingWith :: Plugin -> (CompileRequest -> IO CompileResult) -> Workspace -> Program -> SessionFile -> IO (CompileResult, [String])
typeCheckingWith chosen compiling workspace program session = do
    names <- newIORef []
    result <- compiling (instrumentedRequest (\_ options -> WithHelper (recordingTypeChecked names) chosen options) workspace O0 program session)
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
