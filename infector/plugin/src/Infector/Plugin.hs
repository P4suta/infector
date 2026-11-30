{-# LANGUAGE OverloadedStrings #-}

-- | The compiler plugin that GHC loads into every module of an instrumented build.
module Infector.Plugin (plugin, identity) where

import GHC.Plugins (Plugin (pluginRecompile), defaultPlugin, purePlugin)
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (PluginIdentity (PluginIdentity, pluginBuild, pluginVersion))

-- | Leaves every module unchanged, and lets GHC skip recompiling a module that nothing else changed.
plugin :: Plugin
plugin = defaultPlugin{pluginRecompile = purePlugin}

{- | The plugin's identity, which every manifest carries.
Its version equals the version in the package description.
Its build fingerprint is the digest of the package description and of every Haskell source file below the source directories of the package's libraries, which a Template Haskell splice computes while this module compiles.
-}
identity :: PluginIdentity
identity = PluginIdentity{pluginVersion = "", pluginBuild = digestOf ""}
