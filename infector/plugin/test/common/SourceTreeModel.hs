{-# LANGUAGE OverloadedStrings #-}

{- | The input of a source tree's digest, built from the netstring format alone.
The tests of both plugin suites take expected digests from 'digestOf' of this input, never from the code under test.
-}
module SourceTreeModel (sourceTreeInput) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)

-- | For each file in ascending path order, the netstring of the path's UTF-8 bytes and then the netstring of the file's bytes.
sourceTreeInput :: Map Text ByteString -> ByteString
sourceTreeInput files = mconcat [netstring (encodeUtf8 path) <> netstring content | (path, content) <- Map.toAscList files]
  where
    netstring :: ByteString -> ByteString
    netstring bytes = Char8.pack (show (ByteString.length bytes)) <> ":" <> bytes <> ","
