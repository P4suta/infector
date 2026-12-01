{-# LANGUAGE OverloadedStrings #-}

-- | The command-line interface, which acts as cabal's test wrapper for a nonempty @INFECTOR_CAPTURE_DIR@ and accepts no command yet.
module Main (main) where

import Data.ByteString qualified as ByteString
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding)
import Infector.Adapter.CaptureWrapper (captureSuite)
import Infector.Core.CaptureWrapper (captureDirectoryOf)
import Infector.Core.ExitStatus (ExitStatus (UsageError), exitStatusCode)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (stderr)

{- | Sets the file-system and foreign encodings to UTF-8 with round trips before anything else.
The environment, the arguments, and paths then decode as UTF-8 under any locale, and a byte that isn't UTF-8 becomes a lone surrogate.
Messages go out as UTF-8 bytes, never through a handle's encoding.
The environment, read once, decides the mode through 'captureDirectoryOf' before any argument counts.
-}
main :: IO ()
main = do
    encoding <- mkTextEncoding "UTF-8//ROUNDTRIP"
    setFileSystemEncoding encoding
    setForeignEncoding encoding
    environment <- getEnvironment
    case captureDirectoryOf environment of
        Just directory -> captureSuite directory environment >>= exitWith
        Nothing -> do
            ByteString.hPut stderr "infector: no command exists yet\n"
            exitWith (ExitFailure (exitStatusCode UsageError))
