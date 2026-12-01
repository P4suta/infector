{- | The command-line interface, which acts as cabal's test wrapper for a nonempty @INFECTOR_CAPTURE_DIR@ and otherwise runs the command line's campaign.
Every line and every status comes from the core, so this module decides nothing.
-}
module Main (main) where

import Control.Exception (IOException, SomeAsyncException, SomeException, fromException, handle, throwIO, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (isJust)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding)
import Infector.Adapter.CampaignInterpreter (interpret)
import Infector.Adapter.CaptureWrapper (captureSuite)
import Infector.Core.CaptureWrapper (captureDirectoryOf)
import Infector.Core.ExitStatus (ExitStatus, exitStatusCode)
import Infector.Core.Pipeline (interpretedExit, standardErrorBytes, unexpectedFailureExit)
import Infector.Core.RunCampaign (runCampaign)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitWith)
import System.FilePath (searchPathSeparator)
import System.IO (stderr)
import System.Posix.Signals (Handler (Ignore), installHandler, sigPIPE)

{- | Sets the file-system and foreign encodings to UTF-8 with round trips before anything else.
The environment, the arguments, and paths then decode as UTF-8 under any locale, and a byte that isn't UTF-8 becomes a lone surrogate.
Messages go out as UTF-8 bytes, never through a handle's encoding.
The environment, read once, decides the mode through 'captureDirectoryOf' before any argument counts.

Outside the wrapper's mode, @runCampaign@ takes the arguments with the platform's search-path separator, and @interpret@ runs its program.
@interpretedExit@ and @standardErrorBytes@ give the bytes for standard error and the status.
A synchronous exception that escapes the interpreter ends the run through @unexpectedFailureExit@, and an asynchronous one goes on.
Nothing ever goes to standard output, and the status never depends on whether the write to standard error works.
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
            arguments <- getArgs
            ending <- try @SomeException (interpret (runCampaign searchPathSeparator arguments))
            (outputLines, status) <- case ending of
                Right result -> pure (interpretedExit result)
                Left exception
                    | isAsynchronous exception -> throwIO exception
                    | otherwise -> pure unexpectedFailureExit
            deliver (standardErrorBytes outputLines)
            exitWith (exitCodeOf status)

{- | Writes the bytes to standard error after the program finished and every child ended, and drops a write that fails, so the status stands.
Infector ignores the broken-pipe signal from here on, so a reader that has gone gives a failed write instead of ending infector.
No child starts any more, so no child inherits that disposition.
-}
deliver :: ByteString -> IO ()
deliver bytes = do
    _ <- installHandler sigPIPE Ignore Nothing
    handle (\(_ :: IOException) -> pure ()) (ByteString.hPut stderr bytes)

-- | Whether an exception is asynchronous, such as an interruption, which goes on instead of ending the run as an unexpected failure.
isAsynchronous :: SomeException -> Bool
isAsynchronous exception = isJust (fromException exception :: Maybe SomeAsyncException)

-- | The exit code of a status, where the status 0 is success, since no exit code fails with 0.
exitCodeOf :: ExitStatus -> ExitCode
exitCodeOf status = case exitStatusCode status of
    0 -> ExitSuccess
    code -> ExitFailure code
