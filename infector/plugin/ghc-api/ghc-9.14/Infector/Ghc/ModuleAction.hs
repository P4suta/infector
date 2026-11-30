{-# LANGUAGE DerivingStrategies #-}

-- | What the plugin does with each module that GHC compiles, decided from values that the plugin gathered beforehand.
module Infector.Ghc.ModuleAction (
    PluginFailure (..),
    renderPluginFailure,
    sessionFileOption,
    Instructions,
    instructionsFromFile,
    ModuleFacts (..),
    ModuleAction (..),
    moduleAction,
    manifestPath,
    recompilationFingerprint,
) where

import Control.Exception (IOException, displayException)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Fingerprint (Fingerprint, fingerprintFingerprints, fingerprintString)
import Infector.Protocol.Digest (Digest, renderDigest)
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation, instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions),
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented),
    PluginIdentity (pluginBuild),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
 )
import Infector.Protocol.MutantIdentity (relativeSourcePath)
import Infector.Protocol.Session (
    AbsolutePath,
    Session,
    SessionDecodeFailure,
    SessionDigest,
    decodeSession,
    mutableSourcePath,
    renderAbsolutePath,
    sessionDigest,
    sessionRoot,
 )

-- | Why the plugin stops the compilation: it can't read its instructions or write its record.
type PluginFailure :: Type
data PluginFailure
    = -- | The plugin received these options instead of exactly one, the path of the session file.
      WrongOptionCount [String]
    | -- | Reading the session file at this path failed with this exception.
      UnreadableSession FilePath IOException
    | -- | The bytes of the session file at this path don't decode for this reason.
      UndecodableSession FilePath SessionDecodeFailure
    | -- | The session file at this path lists its own root, this canonical path, as a mutable source file, so no project-relative path names that file.
      MutableRoot FilePath AbsolutePath
    | -- | Writing the manifest at this path failed with this exception.
      UnwritableManifest FilePath IOException
    deriving stock (Show)

-- | The message of the error that stops the compilation, which starts with @infector:@ and names the file at fault.
renderPluginFailure :: PluginFailure -> String
renderPluginFailure failure =
    "infector: " <> case failure of
        WrongOptionCount options -> "expected exactly one plugin option, the path of the session file, but received " <> show (length options) <> ": " <> show options
        UnreadableSession path exception -> "can't read the session file " <> path <> ": " <> displayException exception
        UndecodableSession path reason -> "can't decode the session file " <> path <> ": " <> show reason
        MutableRoot path root -> "the session file " <> path <> " lists its project root " <> Text.unpack (renderAbsolutePath root) <> " as a mutable source file"
        UnwritableManifest path exception -> "can't write the manifest " <> path <> ": " <> displayException exception

-- | The path of the session file, which is the plugin's only option.
sessionFileOption :: [String] -> Either PluginFailure FilePath
sessionFileOption options = case options of
    [path] -> Right path
    _ -> Left (WrongOptionCount options)

-- | A session file that the plugin read and decoded.
type Instructions :: Type
data Instructions = Instructions
    { instructionsPath :: FilePath
    , instructionsDigest :: SessionDigest
    -- ^ The digest of the bytes that the plugin read.
    , instructionsSession :: Session
    }

-- | The instructions that the bytes read from the session file at this path hold.
instructionsFromFile :: FilePath -> ByteString -> Either PluginFailure Instructions
instructionsFromFile path bytes = Instructions path (sessionDigest bytes) <$> first (UndecodableSession path) (decodeSession bytes)

-- | What the plugin knows about a module before it decides what to do with it.
type ModuleFacts :: Type
data ModuleFacts = ModuleFacts
    { factUnit :: Text
    -- ^ The id of the unit that compiles the module, as @-this-unit-id@ spells it.
    , factModule :: Text
    -- ^ The module name.
    , factSource :: Maybe AbsolutePath
    {- ^ The canonical path of the module's source file.
    It's absent for a module without a source file, which no mutable set can hold.
    -}
    , factSourceHash :: Digest
    -- ^ The digest of the source file's bytes that GHC keeps for the module.
    }

-- | What the plugin does with a module.
type ModuleAction :: Type
data ModuleAction
    = -- | The module isn't mutable, so the plugin leaves it unchanged and writes no manifest for it.
      LeaveUnchanged
    | -- | The module is mutable, and the plugin writes this manifest beside its interface file.
      WriteManifest Manifest

{- | The manifest of a module whose canonical source path is in the session's mutable set, and nothing for any other module.
The manifest names the source file by its path relative to the session root and records the module as instrumented without candidates.
-}
moduleAction :: PluginIdentity -> Instructions -> ModuleFacts -> Either PluginFailure ModuleAction
moduleAction identity instructions facts = case factSource facts of
    Just source | isJust (mutableSourcePath session source) -> case relativeSourcePath (sessionRoot session) source of
        Just path ->
            Right . WriteManifest $
                Manifest
                    { manifestPlugin = identity
                    , manifestSession = instructionsDigest instructions
                    , manifestUnit = factUnit facts
                    , manifestModule = factModule facts
                    , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = factSourceHash facts}
                    , manifestOutcome = Instrumented Instrumentation{instrumentationMutants = [], instrumentationRejected = [], instrumentationSkippedRegions = []}
                    }
        Nothing -> Left (MutableRoot (instructionsPath instructions) source)
    _ -> Right LeaveUnchanged
  where
    session :: Session
    session = instructionsSession instructions

-- | The path of a module's manifest: its interface path with @.infector.json@ appended.
manifestPath :: FilePath -> FilePath
manifestPath interface = interface <> ".infector.json"

{- | The fingerprint that GHC compares to decide whether a module compiles again, which GHC asks for without naming a module.
It covers the identity's build fingerprint and every option in order.
-}
recompilationFingerprint :: PluginIdentity -> [String] -> Fingerprint
recompilationFingerprint identity options = fingerprintFingerprints (map fingerprintString (Text.unpack (renderDigest (pluginBuild identity)) : options))
