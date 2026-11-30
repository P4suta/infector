module Infector.Core.ManifestLoad (loadManifest) where

loadManifest :: FilePath -> IO String
loadManifest = readFile
