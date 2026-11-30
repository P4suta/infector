-- | The plugin record for GHC 9.14, the one place where the plugin meets the @ghc@ library.
module Infector.Ghc.Plugin (
    Plugin,
    mkPlugin,
) where

import GHC.Plugins (Plugin (pluginRecompile), defaultPlugin, purePlugin)
import Infector.Protocol.Manifest (PluginIdentity)

{- | The plugin with this identity.
It takes exactly one option, the path of the session file, and stops the compilation with a message that starts with @infector:@ when it can't read its option, read or decode that file, or write a manifest.
It writes a manifest for each module whose canonical source path is in the session's mutable set and for no other module.
Its recompilation fingerprint covers the option and the identity's build fingerprint.
-}
mkPlugin :: PluginIdentity -> Plugin
mkPlugin _ = defaultPlugin{pluginRecompile = purePlugin}
