{-# LANGUAGE DerivingStrategies #-}

{- | The one way that the contract suite starts a process: with an environment that the test states in full.
The wrapper reads its whole environment, so nothing of the suite's own environment may reach it.
-}
module ExactEnvironment (
    Run (..),
    runExactly,
    runExactlyFrom,
    describeRun,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import ProcessLock (exclusively)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode, WriteMode), hClose, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
    CreateProcess (cwd, env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    proc,
    waitForProcess,
    withCreateProcess,
 )

-- | A finished process and the exact bytes of its two output streams.
type Run :: Type
data Run = Run
    { runExitCode :: ExitCode
    , runStandardOutput :: ByteString
    , runStandardError :: ByteString
    }

{- | Runs an executable in a directory with arguments and exactly the given environment, and waits for it to exit.
The process gets the given list as its whole environment, so it inherits no variable of the suite.
Standard input is at its end, and both output streams go to files.
The run holds the process-wide lock, so no swap of the suite's own standard input happens while the process starts.
-}
runExactly :: FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runExactly = runFrom Nothing

{- | Runs an executable as 'runExactly' does, but with this regular file as its standard input.
A regular file never blocks a read, so a child that inherits the standard input and reads it gets the file's bytes at once.
-}
runExactlyFrom :: FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runExactlyFrom input = runFrom (Just input)

-- | Runs an executable with exactly the given environment and the standard input that the first argument names, or one at its end.
runFrom :: Maybe FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runFrom input executable directory arguments environment =
    exclusively . withSystemTempDirectory "infector-contract-streams" $ \streams -> do
        let outputPath = streams </> "stdout"
            errorPath = streams </> "stderr"
        exitCode <-
            withBinaryFile outputPath WriteMode $ \outputHandle ->
                withBinaryFile errorPath WriteMode $ \errorHandle ->
                    withInput $ \inputStream ->
                        withCreateProcess
                            (proc executable arguments)
                                { cwd = Just directory
                                , env = Just environment
                                , std_in = inputStream
                                , std_out = UseHandle outputHandle
                                , std_err = UseHandle errorHandle
                                }
                            (\created _ _ process -> traverse_ hClose created >> waitForProcess process)
        Run exitCode <$> ByteString.readFile outputPath <*> ByteString.readFile errorPath
  where
    withInput :: (StdStream -> IO a) -> IO a
    withInput action = case input of
        Nothing -> action CreatePipe
        Just path -> withBinaryFile path ReadMode (action . UseHandle)

-- | The exit status and both output streams of a run, which hold only what the synthetic environment gave the process.
describeRun :: Run -> String
describeRun run =
    unlines
        [ "exit status: " <> show (runExitCode run)
        , "standard output: " <> show (Text.unpack (decodeUtf8Lenient (runStandardOutput run)))
        , "standard error: " <> show (Text.unpack (decodeUtf8Lenient (runStandardError run)))
        ]
