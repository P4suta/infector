{-# LANGUAGE OverloadedStrings #-}

{- | The effects of cabal's test wrapper: it reads the arguments and the working directory, asks 'decideCapture' what to write, and writes it.
It never runs the suite executable.
-}
module Infector.Adapter.CaptureWrapper (captureSuite) where

import Control.Exception (IOException, SomeAsyncException, SomeException, bracketOnError, catch, fromException, throwIO, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text.Encoding (encodeUtf8)
import Infector.Core.CaptureWrapper (
    CaptureDecision (WriteCapture, WriteFailureMarker),
    WrapperFailure (UnexpectedFailure, UnwritableCaptureDirectory),
    decideCapture,
    failureMarkerContent,
    renderWrapperFailure,
 )
import Infector.Core.ExitStatus (ExitStatus (GatePassed, InfrastructureError), exitStatusCode)
import System.Directory (getCurrentDirectory, removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (searchPathSeparator, (</>))
import System.IO (hClose, openBinaryTempFile, stderr)

{- | Writes what the decision names into this capture directory, given the wrapper's whole environment, and gives the wrapper's exit status.
The working directory comes from the operating system in its physical spelling.
Any synchronous exception, such as a working directory that the operating system can't give, ends as 'UnexpectedFailure' with no file.
An asynchronous exception passes on, and the caller exits outside this handler, so the exit itself never counts as a failure.
-}
captureSuite :: FilePath -> [(String, String)] -> IO ExitCode
captureSuite directory environment = capture `catch` unexpected
  where
    capture :: IO ExitCode
    capture = do
        arguments <- getArgs
        workingDirectory <- getCurrentDirectory
        case decideCapture searchPathSeparator environment arguments workingDirectory of
            WriteCapture name bytes -> do
                written <- writeAtomically directory name bytes
                if written then pure (statusOf GatePassed) else reportFailure UnwritableCaptureDirectory
            WriteFailureMarker name failure -> do
                written <- writeAtomically directory name (failureMarkerContent failure)
                reportFailure (if written then failure else UnwritableCaptureDirectory)

    unexpected :: SomeException -> IO ExitCode
    unexpected exception = case fromException exception of
        Just (_ :: SomeAsyncException) -> throwIO exception
        Nothing -> reportFailure UnexpectedFailure

-- | Writes the failure's line after its prefix to standard error as UTF-8 bytes, and gives the status of an infrastructure error.
reportFailure :: WrapperFailure -> IO ExitCode
reportFailure failure = do
    ByteString.hPut stderr (encodeUtf8 ("infector: capture failed: " <> renderWrapperFailure failure <> "\n"))
    pure (statusOf InfrastructureError)

statusOf :: ExitStatus -> ExitCode
statusOf status = case exitStatusCode status of
    0 -> ExitSuccess
    code -> ExitFailure code

{- | Writes the bytes to a temporary file in the directory and renames it to the name, so the name appears only with every byte.
The temporary file starts with a full stop and ends with @.tmp@, and the writer removes it when a step fails.
The result is 'True' when the name holds the bytes, and a directory that refuses any step gives 'False'.
-}
writeAtomically :: FilePath -> FilePath -> ByteString -> IO Bool
writeAtomically directory name bytes =
    either (\(_ :: IOException) -> False) (const True)
        <$> try
            ( bracketOnError
                (openBinaryTempFile directory ("." <> name <> ".tmp"))
                (\(temporary, handle) -> hClose handle >> removeFile temporary)
                ( \(temporary, handle) -> do
                    ByteString.hPut handle bytes
                    hClose handle
                    renameFile temporary (directory </> name)
                )
            )
