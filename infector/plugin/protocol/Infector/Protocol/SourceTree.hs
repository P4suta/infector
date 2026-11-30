{-# LANGUAGE OverloadedStrings #-}

{- | The digest of a tree of source files, from which the plugin takes its build fingerprint.
A Template Haskell splice in the plugin's public library finds and reads the files, and this function digests them.
-}
module Infector.Protocol.SourceTree (sourceTreeDigest) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Infector.Protocol.Digest (Digest, digestOf)

{- | The digest of the files, each named by its path relative to the package directory with @/@ between its directories.
Its input holds two netstrings per file, in ascending order of the paths.
The first holds the path's UTF-8 bytes, and the second holds the file's exact bytes.
-}
sourceTreeDigest :: Map Text ByteString -> Digest
sourceTreeDigest files = digestOf (mconcat [netstring (encodeUtf8 path) <> netstring content | (path, content) <- Map.toAscList files])
  where
    netstring :: ByteString -> ByteString
    netstring bytes = Char8.pack (show (ByteString.length bytes)) <> ":" <> bytes <> ","
