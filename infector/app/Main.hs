{- | The command-line interface, which acts as cabal's test wrapper for a nonempty @INFECTOR_CAPTURE_DIR@ and otherwise runs the command line's campaign.
Every line and every status comes from the core, so this module decides nothing.
-}
module Main (main) where

import Control.Exception (IOException, SomeAsyncException, SomeException, fromException, handle, throwIO, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (isJust)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding)
import Infector.Adapter.CampaignInterpreter (interpretProject)
import Infector.Adapter.CaptureWrapper (captureSuite)
import Infector.Core.CaptureWrapper (captureDirectoryOf)
import Infector.Core.ExitStatus (ExitStatus, exitStatusCode)
import Infector.Core.Pipeline (RunOutcome (HelpRequested), interpretedExit, outputBytes, unexpectedFailureExit)
import Infector.Core.RunCampaign (runCampaign)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitWith)
import System.FilePath (searchPathSeparator)
import System.IO (Handle, hFlush, stderr, stdout)

{- | Sets the file-system and foreign encodings to UTF-8 with round trips before anything else.
The environment, the arguments, and paths then decode as UTF-8 under any locale, and a byte that isn't UTF-8 becomes a lone surrogate.
Messages go out as UTF-8 bytes, never through a handle's encoding.
The environment, read once, decides the mode through 'captureDirectoryOf' before any argument counts.

Outside the wrapper's mode, @runCampaign@ takes the arguments with the platform's search-path separator, and @interpretProject@ runs its program.
@interpretedExit@ and @outputBytes@ give the status and the UTF-8 output.
A synchronous exception that escapes the interpreter ends the run through @unexpectedFailureExit@, and an asynchronous one goes on.
Requested help goes to standard output and campaign diagnostics go to standard error.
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
            ending <- try @SomeException (interpretProject (runCampaign searchPathSeparator arguments))
            (outputLines, status) <- case ending of
                Right result -> pure (interpretedExit result)
                Left exception
                    | isAsynchronous exception -> throwIO exception
                    | otherwise -> pure unexpectedFailureExit
            let stream = case ending of
                    Right (Right HelpRequested) -> stdout
                    _ -> stderr
            deliver stream (outputBytes outputLines)
            exitWith (exitCodeOf status)

{- | Write and flush the final output while preserving the exit status if the reader closes the pipe.
Infector never changes the disposition of the broken-pipe signal.
GHC's runtime already catches that signal, so a write into a pipe without a reader fails with an error, which the write drops.
-}
deliver :: Handle -> ByteString -> IO ()
deliver stream bytes = handle (\(_ :: IOException) -> pure ()) (ByteString.hPut stream bytes >> hFlush stream)

-- | Whether an exception is asynchronous, such as an interruption, which goes on instead of ending the run as an unexpected failure.
isAsynchronous :: SomeException -> Bool
isAsynchronous exception = isJust (fromException exception :: Maybe SomeAsyncException)

-- | The exit code of a status, where the status 0 is success, since no exit code fails with 0.
exitCodeOf :: ExitStatus -> ExitCode
exitCodeOf status = case exitStatusCode status of
    0 -> ExitSuccess
    code -> ExitFailure code
