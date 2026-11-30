{-# LANGUAGE OverloadedStrings #-}

-- | The framing that mutant ids and the build fingerprint put around each field before they digest it.
module Infector.Protocol.Netstring (netstring) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8

-- | The decimal length of the bytes, a colon, the bytes, and a comma, so @abc@ becomes @3:abc,@.
netstring :: ByteString -> ByteString
netstring bytes = Char8.pack (show (ByteString.length bytes)) <> ":" <> bytes <> ","
