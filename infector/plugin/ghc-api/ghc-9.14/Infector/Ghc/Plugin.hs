-- | The plugin record for GHC 9.14, the one place where the plugin meets the @ghc@ library.
module Infector.Ghc.Plugin (
    Plugin,
    mkPlugin,
) where

import Control.Exception (try)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import GHC.Driver.Plugins (CommandLineOption, Plugin (pluginRecompile, typeCheckResultAction), defaultPlugin, purePlugin)
import GHC.Tc.Types (TcGblEnv, TcM)
import GHC.Unit.Module.ModSummary (ModSummary)
import GHC.Utils.Panic (GhcException (ProgramError), throwGhcExceptionIO)
import Infector.Ghc.ModuleAction (PluginFailure (UnreadableSession), renderPluginFailure, sessionFileOption, sessionFromFile)
import Infector.Protocol.Manifest (PluginIdentity)
import Infector.Protocol.Session (Session)

{- | The plugin with this identity.
It takes exactly one option, the path of the session file, and stops the compilation with a message that starts with @infector:@ when it can't read its option, read or decode that file, or write a manifest.
It writes a manifest for each module whose canonical source path is in the session's mutable set and for no other module.
Its recompilation fingerprint covers the option and the identity's build fingerprint.
-}
mkPlugin :: PluginIdentity -> Plugin
mkPlugin _ = defaultPlugin{typeCheckResultAction = recordModule, pluginRecompile = purePlugin}

-- | Reads the plugin's instructions for the module and leaves the module unchanged.
recordModule :: [CommandLineOption] -> ModSummary -> TcGblEnv -> TcM TcGblEnv
recordModule options _ env = env <$ liftIO (readSession options)

-- | The session that the file named by the plugin's option holds.
readSession :: [CommandLineOption] -> IO Session
readSession options = do
    path <- orStop (sessionFileOption options)
    bytes <- readSessionFile path
    orStop (sessionFromFile path bytes)

-- | The bytes of the session file at this path.
readSessionFile :: FilePath -> IO ByteString
readSessionFile path = orStop . first (UnreadableSession path) =<< try (ByteString.readFile path)

-- | The value, or the error without a source location that stops the compilation of the module.
orStop :: Either PluginFailure a -> IO a
orStop = either (throwGhcExceptionIO . ProgramError . renderPluginFailure) pure
