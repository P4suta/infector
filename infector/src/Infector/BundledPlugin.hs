{-# LANGUAGE TemplateHaskell #-}

-- | The plugin sources shipped with the executable and the fingerprint of their compiler adapter.
module Infector.BundledPlugin (pluginSources, bundledPluginBuild) where

import Data.ByteString (ByteString)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Infector.Adapter.PluginSources (embedPluginSources)
import Infector.Protocol.Digest (Digest)
import Infector.Protocol.SourceTree (sourceTreeDigest)

pluginSources :: [(FilePath, ByteString)]
pluginSources = $(embedPluginSources)

bundledPluginBuild :: Digest
bundledPluginBuild = sourceTreeDigest (Map.fromList [(Text.pack path, bytes) | (path, bytes) <- pluginSources])
