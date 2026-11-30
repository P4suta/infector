-- | The plugin record for GHC 9.14, the one place where the plugin meets the @ghc@ library.
module Infector.Ghc.Plugin (
    Plugin,
    mkPlugin,
) where

import Control.Exception (SomeAsyncException, bracketOnError, evaluate, fromException, throwIO, try, tryJust)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (fromMaybe, isJust)
import Data.Text qualified as Text
import GHC.Data.IOEnv (getEnv, runIOEnv)
import GHC.Driver.Plugins (CommandLineOption, Plugin (pluginRecompile, typeCheckResultAction), PluginRecompile (MaybeRecompile), defaultPlugin)
import GHC.Tc.Errors.Types (TcRnMessage)
import GHC.Tc.Types (TcGblEnv, TcM)
import GHC.Tc.Utils.Monad (tryTc)
import GHC.Types.Error (Messages, getErrorMessages)
import GHC.Unit.Module.Location (ml_hs_file)
import GHC.Unit.Module.ModSummary (ModSummary (ms_hs_hash, ms_location), msHiFilePath, ms_mod_name, ms_unitid)
import GHC.Unit.Types (unitIdString)
import GHC.Utils.Error (pprMsgEnvelopeBagWithLocDefault)
import GHC.Utils.Outputable (defaultSDocContext, renderWithContext)
import GHC.Utils.Panic (GhcException (ProgramError), throwGhcExceptionIO)
import Infector.Ghc.ModuleAction (
    InspectionFailure (TypecheckerErrors, UnexpectedException, UnreadableSource),
    Instructions,
    ModuleAction (Inspect, LeaveUnchanged),
    ModuleFacts (ModuleFacts, factModule, factSource, factSourceHash, factUnit),
    MutableModule (mutableFile, mutableManifest),
    PluginFailure (UnreadableSession, UnwritableManifest),
    checkedSource,
    instructionsFromFile,
    manifestPath,
    moduleAction,
    recompilationFingerprint,
    renderInspectionFailure,
    renderPluginFailure,
    sessionFileOption,
 )
import Infector.Protocol.Digest (fingerprintDigest)
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation, instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions),
    ModuleOutcome (Instrumented, InternalError),
    PluginIdentity,
    encodeManifest,
 )
import Infector.Protocol.Session (AbsolutePath, parseAbsolutePath, renderAbsolutePath)
import Language.Haskell.Syntax.Module.Name (moduleNameString)
import System.Directory (canonicalizePath, createDirectoryIfMissing, removeFile, renameFile)
import System.FilePath (takeDirectory, takeFileName)
import System.IO (Handle, hClose, openBinaryTempFileWithDefaultPermissions)

{- | The plugin with this identity.
It takes exactly one option, the path of the session file.
It stops the compilation with a message that starts with @infector:@ when it can't read its option, read or decode that file, or write a manifest.
It writes a manifest for each module whose canonical source path is in the session's mutable set and for no other module.
Every other failure while it inspects a mutable module leaves the module unchanged, and the manifest records it as an internal error.
Its recompilation fingerprint covers the option and the identity's build fingerprint.
-}
mkPlugin :: PluginIdentity -> Plugin
mkPlugin identity =
    defaultPlugin
        { typeCheckResultAction = recordModule identity
        , pluginRecompile = pure . MaybeRecompile . recompilationFingerprint identity
        }

-- | Reads the plugin's instructions, gathers the facts about the module, and performs what 'moduleAction' decides.
recordModule :: PluginIdentity -> [CommandLineOption] -> ModSummary -> TcGblEnv -> TcM TcGblEnv
recordModule identity options summary env = do
    instructions <- liftIO (readInstructions options)
    facts <- liftIO (moduleFacts summary)
    case moduleAction identity instructions facts of
        LeaveUnchanged -> pure env
        Inspect target -> do
            inspected <- absorbing (inspect target env)
            let (result, manifest) = either (\failure -> (env, encodeManifest (mutableManifest target (InternalError (renderInspectionFailure failure))))) id inspected
            liftIO (writeManifest (manifestPath (msHiFilePath summary)) manifest)
            pure result

{- | The module after the plugin's inspection, and the bytes of its manifest, both evaluated.
The plugin reads the module's source file again and checks it before it looks at the module.
-}
inspect :: MutableModule -> TcGblEnv -> TcM (TcGblEnv, ByteString)
inspect target env = do
    bytes <- liftIO (readSource (mutableFile target))
    _ <- either (liftIO . throwIO) pure (checkedSource target bytes)
    manifest <- liftIO (evaluate (encodeManifest (mutableManifest target (Instrumented Instrumentation{instrumentationMutants = [], instrumentationRejected = [], instrumentationSkippedRegions = []}))))
    pure (env, manifest)

-- | The bytes of the source file at this canonical path.
readSource :: AbsolutePath -> IO ByteString
readSource file = either (throwIO . UnreadableSource file) pure =<< try (ByteString.readFile (Text.unpack (renderAbsolutePath file)))

{- | The result of the action, or the failure that it raised or reported.
Every synchronous exception and every error that the action reports to the type checker is such a failure, and the action's errors never reach the module's own messages.
Asynchronous exceptions pass through.
-}
absorbing :: TcM a -> TcM (Either InspectionFailure a)
absorbing action = do
    environment <- getEnv
    attempt <- liftIO (tryJust synchronous (runIOEnv environment (tryTc action)))
    pure $ case attempt of
        Left exception -> Left (fromMaybe (UnexpectedException exception) (fromException exception))
        Right (Nothing, messages) -> Left (TypecheckerErrors (renderedErrors messages))
        Right (Just value, messages)
            | null (getErrorMessages messages) -> Right value
            | otherwise -> Left (TypecheckerErrors (renderedErrors messages))
  where
    synchronous exception
        | isJust (fromException @SomeAsyncException exception) = Nothing
        | otherwise = Just exception

renderedErrors :: Messages TcRnMessage -> [String]
renderedErrors = map (renderWithContext defaultSDocContext) . pprMsgEnvelopeBagWithLocDefault . getErrorMessages

-- | The instructions in the session file that the plugin's option names.
readInstructions :: [CommandLineOption] -> IO Instructions
readInstructions options = do
    path <- orStop (sessionFileOption options)
    bytes <- orStop . first (UnreadableSession path) =<< try (ByteString.readFile path)
    orStop (instructionsFromFile path bytes)

moduleFacts :: ModSummary -> IO ModuleFacts
moduleFacts summary = do
    source <- maybe (pure Nothing) sourcePath (ml_hs_file (ms_location summary))
    pure
        ModuleFacts
            { factUnit = Text.pack (unitIdString (ms_unitid summary))
            , factModule = Text.pack (moduleNameString (ms_mod_name summary))
            , factSource = source
            , factSourceHash = fingerprintDigest (ms_hs_hash summary)
            }

-- | The canonical path of a source file that GHC names relative to its working directory or absolutely: the real path, with every symbolic link resolved.
sourcePath :: FilePath -> IO (Maybe AbsolutePath)
sourcePath file = parseAbsolutePath . Text.pack <$> canonicalizePath file

-- | Writes the manifest's bytes at this path, or stops the compilation when that fails.
writeManifest :: FilePath -> ByteString -> IO ()
writeManifest path bytes = orStop . first (UnwritableManifest path) =<< try (writeAtomically path bytes)

{- | Replaces the file at the path with the bytes, and first creates the directory of the path when it doesn't exist.
The bytes go to a temporary file in the same directory, which a rename then moves to the path, and a failed write removes the temporary file.
-}
writeAtomically :: FilePath -> ByteString -> IO ()
writeAtomically path bytes = do
    createDirectoryIfMissing True directory
    bracketOnError (openBinaryTempFileWithDefaultPermissions directory (takeFileName path <> ".tmp")) discard $ \(temporary, handle) -> do
        ByteString.hPut handle bytes
        hClose handle
        renameFile temporary path
  where
    directory :: FilePath
    directory = takeDirectory path

    discard :: (FilePath, Handle) -> IO ()
    discard (temporary, handle) = hClose handle *> removeFile temporary

-- | The value, or the error without a source location that stops the compilation of the module.
orStop :: Either PluginFailure a -> IO a
orStop = either (throwGhcExceptionIO . ProgramError . renderPluginFailure) pure
