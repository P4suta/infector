{-# LANGUAGE TemplateHaskell #-}

{- | The compiler plugin that GHC loads into every module of an instrumented build.
Read 'pluginVersion' and 'pluginBuild' from 'identity' to identify the linked plugin.
'renderDigest' writes the build fingerprint as 16 lowercase hexadecimal digits.
This library doesn't depend on the @ghc@ library, because the internal library @ghc-api@ re-exports the 'Plugin' type.
-}
module Infector.Plugin (
    plugin,
    identity,
    PluginIdentity,
    pluginVersion,
    pluginBuild,
    Digest,
    renderDigest,
) where

import Data.Text qualified as Text
import Data.Version (showVersion)
import Infector.Ghc.Catalog (productCatalog)
import Infector.Ghc.Plugin (Plugin, mkModulePlugin)
import Infector.Plugin.BuildFingerprint (buildFingerprint)
import Infector.Protocol.Digest (Digest, renderDigest)
import Infector.Protocol.Manifest (PluginIdentity (PluginIdentity, pluginBuild, pluginVersion))
import PackageInfo_infector_plugin (version)

-- | The plugin that @-fplugin@ loads by this module's name, built with the product's catalog and this package's identity.
plugin :: Plugin
plugin = mkModulePlugin productCatalog identity

{- | The plugin's identity, which every manifest carries.
Its version equals the version in the package description.
Its build fingerprint is the digest of the package description and of every file with an extension of @.hs@ or @.inc@ below @src@, @protocol@, and @ghc-api@.
A Template Haskell splice computes that digest while this module compiles.
-}
identity :: PluginIdentity
identity = PluginIdentity{pluginVersion = Text.pack (showVersion version), pluginBuild = $(buildFingerprint)}
