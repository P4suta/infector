{- | The tests that prove the harness itself with fixtures that never meet the plugin.
They pass whatever the plugin does, so a failure here means that no other result of this suite counts.
-}
module HarnessTests (harnessTests) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import GHC.Driver.Plugins (Plugin (driverPlugin, parsedResultAction, typeCheckResultAction), defaultPlugin)
import GHC.Utils.Panic (GhcException (CmdLineError, ProgramError), throwGhcExceptionIO)
import Harness.Session (
    CompileRequest (CompileRequest, requestOptimisation, requestOutput, requestOutputDirectory, requestPlugin, requestTargets, requestUnitId),
    Diagnostic (diagnosticCode, diagnosticKind, diagnosticLocation, diagnosticText),
    Harness,
    Location (Location),
    MessageKind (ErrorMessage),
    Optimisation (O0),
    Output (Executable, NoLink),
    PluginUse (WithHelper, WithPlugin, WithoutPlugin),
    compile,
 )
import Harness.Workspace (Workspace (workspaceOutput, workspaceRoot, workspaceUnitId), copyFixture, runExecutable, withWorkspace)
import Outcomes (assertCompiled, assertNotCompiled)
import PluginSessions (filesBelow)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (makeRelative, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

harnessTests :: Harness -> TestTree
harnessTests harness =
    testGroup
        "harness"
        ( [smokeTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [canaryTest harness, typecheckProbeTest harness, driverProbeTest harness, helperOrderTest harness, copyTest]
        )

-- | Proves that a copy of a fixture holds the same files with the same bytes below its own directory, subdirectories included.
copyTest :: TestTree
copyTest =
    testCase "copies a fixture directory with its subdirectories into the workspace byte for byte" . withWorkspace $ \workspace -> do
        copy <- copyFixture workspace fixture
        copy @?= workspaceRoot workspace </> "plumbing"
        originals <- filesBelow fixture
        copies <- filesBelow copy
        map (makeRelative copy) copies @?= map (makeRelative fixture) originals
        copied <- traverse ByteString.readFile copies
        original <- traverse ByteString.readFile originals
        copied @?= original
  where
    fixture :: FilePath
    fixture = "fixtures/plumbing"

smokeTest :: Harness -> Optimisation -> TestTree
smokeTest harness optimisation =
    testCase ("compiles, links, and runs a fixture without the plugin at " <> show optimisation) . withWorkspace $ \workspace -> do
        let executable = workspaceRoot workspace </> "smoke"
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = optimisation
                    , requestPlugin = WithoutPlugin
                    , requestOutput = Executable executable
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = ["fixtures/harness/smoke/Main.hs"]
                    }
        assertCompiled result
        run <- runExecutable workspace executable []
        run @?= (ExitSuccess, "infector harness smoke\n", "")

-- | Proves that a test sees GHC's errors as values, with their codes and locations, and that a failed compilation reads as one.
canaryTest :: Harness -> TestTree
canaryTest harness =
    testCase "captures the type error of a fixture as an error with its code and location" . withWorkspace $ \workspace -> do
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = O0
                    , requestPlugin = WithoutPlugin
                    , requestOutput = NoLink
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = [mistyped]
                    }
        diagnostics <- assertNotCompiled result
        [(diagnosticCode diagnostic, diagnosticLocation diagnostic) | diagnostic <- diagnostics, diagnosticKind diagnostic == ErrorMessage]
            @?= [(Just "GHC-83865", Just (Location mistyped 4 12))]
  where
    mistyped :: FilePath
    mistyped = "fixtures/harness/canary/Mistyped.hs"

{- | Proves that a plugin registered with options receives them, and that a 'GhcException' it throws while a module compiles reads as a failed compilation with the exception's message.
GHC catches such an exception inside 'GHC.load', logs it as an error without a location, and returns 'GHC.Failed'.
-}
typecheckProbeTest :: Harness -> TestTree
typecheckProbeTest harness =
    testCase "reports an exception that a plugin throws while a module compiles as a failure with its message" $ do
        diagnostics <- probe harness defaultPlugin{typeCheckResultAction = \options _ _ -> liftIO (throwGhcExceptionIO (ProgramError (received options)))}
        [(diagnosticKind diagnostic, diagnosticLocation diagnostic) | diagnostic <- diagnostics, received probeOptions `isInfixOf` diagnosticText diagnostic]
            @?= [(ErrorMessage, Nothing)]

{- | Proves the same for a 'GhcException' that escapes 'GHC.load', such as one that a plugin throws from 'driverPlugin'.
The harness turns it into a failed compilation whose last message is an error without a location.
-}
driverProbeTest :: Harness -> TestTree
driverProbeTest harness =
    testCase "reports an exception that a plugin throws before any module compiles as a failure with its message" $ do
        diagnostics <- probe harness defaultPlugin{driverPlugin = \options _ -> throwGhcExceptionIO (CmdLineError (received options))}
        [(diagnosticKind diagnostic, diagnosticLocation diagnostic) | diagnostic <- diagnostics, received probeOptions `isInfixOf` diagnosticText diagnostic]
            @?= [(ErrorMessage, Nothing)]

-- | Proves that a session with a helper plugin runs the helper's action of each phase first, and that the helper receives no options.
helperOrderTest :: Harness -> TestTree
helperOrderTest harness =
    testCase "runs a helper plugin's action of each phase before the plugin's, and gives the options to the plugin alone" . withWorkspace $ \workspace -> do
        events <- newIORef []
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = O0
                    , requestPlugin = WithHelper (recording events "helper") (recording events "plugin") probeOptions
                    , requestOutput = NoLink
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = ["fixtures/harness/smoke/Main.hs"]
                    }
        assertCompiled result
        recorded <- readIORef events
        reverse recorded
            @?= [ "helper parsed with []"
                , "plugin parsed with " <> show probeOptions
                , "helper type-checked with []"
                , "plugin type-checked with " <> show probeOptions
                ]

-- | A plugin that records, under this name, each module it parses and type-checks together with the options it receives.
recording :: IORef [String] -> String -> Plugin
recording events name =
    defaultPlugin
        { parsedResultAction = \options _ parsed -> parsed <$ record ("parsed with " <> show options)
        , typeCheckResultAction = \options _ env -> env <$ record ("type-checked with " <> show options)
        }
  where
    record :: (MonadIO m) => String -> m ()
    record event = liftIO (atomicModifyIORef' events (\earlier -> ((name <> " " <> event) : earlier, ())))

-- | Compiles the smoke fixture without linking, with the probe as the static plugin, and returns the messages of the failure that the probe causes.
probe :: Harness -> Plugin -> IO [Diagnostic]
probe harness plugin = withWorkspace $ \workspace -> do
    result <-
        compile
            harness
            CompileRequest
                { requestOptimisation = O0
                , requestPlugin = WithPlugin plugin probeOptions
                , requestOutput = NoLink
                , requestOutputDirectory = workspaceOutput workspace
                , requestUnitId = workspaceUnitId workspace
                , requestTargets = ["fixtures/harness/smoke/Main.hs"]
                }
    assertNotCompiled result

probeOptions :: [String]
probeOptions = ["first option", "second option"]

received :: [String] -> String
received options = "probe: received " <> show options
