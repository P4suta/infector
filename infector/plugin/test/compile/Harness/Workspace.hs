{-# LANGUAGE DerivingStrategies #-}

-- | The fresh directory and unit id of one session, and the run of an executable that a session linked.
module Harness.Workspace (
    Workspace (..),
    withWorkspace,
    runExecutable,
) where

import Data.Kind (Type)
import Data.Unique (hashUnique, newUnique)
import System.Directory (canonicalizePath)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (cwd, env), proc, readCreateProcessWithExitCode)

type Workspace :: Type
data Workspace = Workspace
    { workspaceRoot :: FilePath
    -- ^ The canonical path of a fresh directory, which the harness removes afterwards.
    , workspaceOutput :: FilePath
    -- ^ The session's output directory below the root, which GHC creates.
    , workspaceUnitId :: String
    -- ^ A unit id that no other workspace of this process has.
    }
    deriving stock (Show)

withWorkspace :: (Workspace -> IO a) -> IO a
withWorkspace use = withSystemTempDirectory "infector-plugin-compile" $ \temporary -> do
    root <- canonicalizePath temporary
    unique <- newUnique
    use Workspace{workspaceRoot = root, workspaceOutput = root </> "build", workspaceUnitId = "fixture-" <> show (hashUnique unique)}

-- | Runs an executable without arguments or standard input, in the workspace root, with exactly this environment, and returns its exit code, standard output, and standard error.
runExecutable :: Workspace -> FilePath -> [(String, String)] -> IO (ExitCode, String, String)
runExecutable workspace path environment = readCreateProcessWithExitCode (proc path []){cwd = Just (workspaceRoot workspace), env = Just environment} ""
