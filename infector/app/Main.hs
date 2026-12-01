{-# LANGUAGE OverloadedStrings #-}

-- | The command-line interface, which accepts no command yet.
module Main (main) where

import Data.ByteString qualified as ByteString
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding)
import Infector.Core.ExitStatus (ExitStatus (UsageError), exitStatusCode)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (stderr)

{- | Sets the file-system and foreign encodings to UTF-8 with round trips before anything else.
The environment, the arguments, and paths then decode as UTF-8 under any locale, and a byte that isn't UTF-8 becomes a lone surrogate.
Messages go out as UTF-8 bytes, never through a handle's encoding.
-}
main :: IO ()
main = do
    encoding <- mkTextEncoding "UTF-8//ROUNDTRIP"
    setFileSystemEncoding encoding
    setForeignEncoding encoding
    ByteString.hPut stderr "infector: no command exists yet\n"
    exitWith (ExitFailure (exitStatusCode UsageError))
