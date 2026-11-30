{-# LANGUAGE DerivingStrategies #-}

-- | Runs of a real process with standard input at its end and the two output streams captured separately.
module CapturedRun (
    CapturedRun (..),
    runCaptured,
    describeRun,
) where

import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
    CreateProcess (cwd, env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    proc,
    waitForProcess,
    withCreateProcess,
 )

-- | A finished process.
type CapturedRun :: Type
data CapturedRun = CapturedRun
    { runCommand :: [String]
    -- ^ The executable followed by its arguments.
    , runDirectory :: FilePath
    , runExitCode :: ExitCode
    , runStandardOutput :: Text
    , runStandardError :: Text
    }
    deriving stock (Show)

{- | Runs an executable with arguments in a directory with exactly the given environment, and waits for it to exit.
Both output streams go to files, which apply no back-pressure.
-}
runCaptured :: FilePath -> FilePath -> [String] -> [(String, String)] -> IO CapturedRun
runCaptured directory executable arguments environment =
    withSystemTempDirectory "infector-e2e-streams" $ \streams -> do
        let outputPath = streams </> "stdout"
            errorPath = streams </> "stderr"
        exitCode <-
            withBinaryFile outputPath WriteMode $ \outputHandle ->
                withBinaryFile errorPath WriteMode $ \errorHandle ->
                    withCreateProcess
                        (proc executable arguments)
                            { cwd = Just directory
                            , env = Just environment
                            , std_in = CreatePipe
                            , std_out = UseHandle outputHandle
                            , std_err = UseHandle errorHandle
                            }
                        (\input _ _ process -> traverse_ hClose input >> waitForProcess process)
        CapturedRun (executable : arguments) directory exitCode <$> readUtf8 outputPath <*> readUtf8 errorPath
  where
    readUtf8 :: FilePath -> IO Text
    readUtf8 path = decodeUtf8Lenient <$> ByteString.readFile path

-- | The command, its working directory, its exit status, and both output streams, without the environment, which can hold secrets.
describeRun :: CapturedRun -> String
describeRun run =
    unlines
        [ "command: " <> unwords (map show (runCommand run))
        , "working directory: " <> runDirectory run
        , "exit status: " <> show (runExitCode run)
        , "standard output:"
        , Text.unpack (runStandardOutput run)
        , "standard error:"
        , Text.unpack (runStandardError run)
        ]
