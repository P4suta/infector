{-# LANGUAGE TemplateHaskell #-}

{- | The compiler plugin that GHC loads into every module of an instrumented build.
This library doesn't depend on the @ghc@ library, because the internal library @ghc-api@ re-exports the 'Plugin' type.
-}
module Infector.Plugin (plugin, identity) where

import Data.Text qualified as Text
import Data.Version (showVersion)
import Infector.Ghc.Plugin (Plugin, mkPlugin)
import Infector.Plugin.BuildFingerprint (buildFingerprint)
import Infector.Protocol.Manifest (PluginIdentity (PluginIdentity, pluginBuild, pluginVersion))
import PackageInfo_infector_plugin (version)

-- | The plugin that @-fplugin=Infector.Plugin@ loads, built with this package's identity.
plugin :: Plugin
plugin = mkPlugin identity

{- | The plugin's identity, which every manifest carries.
Its version equals the version in the package description.
Its build fingerprint is the digest of the package description and of every Haskell source file below the source directories of the package's libraries, which a Template Haskell splice computes while this module compiles.
-}
identity :: PluginIdentity
identity = PluginIdentity{pluginVersion = Text.pack (showVersion version), pluginBuild = $(buildFingerprint)}
