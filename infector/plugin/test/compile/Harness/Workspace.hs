{-# LANGUAGE DerivingStrategies #-}

-- | The fresh directory and unit id of one session, copies of fixtures in it, and the run of an executable that a session linked.
module Harness.Workspace (
    Workspace (..),
    withWorkspace,
    copyFixture,
    runExecutable,
) where

import Data.Foldable (for_)
import Data.Kind (Type)
import Data.Unique (hashUnique, newUnique)
import System.Directory (canonicalizePath, copyFile, createDirectory, doesDirectoryExist, listDirectory)
import System.Exit (ExitCode)
import System.FilePath (dropTrailingPathSeparator, takeFileName, (</>))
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

{- | Copies every file below a fixture directory, named relative to the plugin package directory, into a new directory of the same name in the workspace root.
Returns the copy's path, which is canonical because the workspace root is.
A test that changes a fixture's files works on such a copy.
-}
copyFixture :: Workspace -> FilePath -> IO FilePath
copyFixture workspace fixture = copy <$ copyTree fixture copy
  where
    copy :: FilePath
    copy = workspaceRoot workspace </> takeFileName (dropTrailingPathSeparator fixture)

    copyTree :: FilePath -> FilePath -> IO ()
    copyTree from to = do
        createDirectory to
        entries <- listDirectory from
        for_ entries $ \entry -> do
            isDirectory <- doesDirectoryExist (from </> entry)
            (if isDirectory then copyTree else copyFile) (from </> entry) (to </> entry)

-- | Runs an executable without arguments or standard input, in the workspace root, with exactly this environment, and returns its exit code, standard output, and standard error.
runExecutable :: Workspace -> FilePath -> [(String, String)] -> IO (ExitCode, String, String)
runExecutable workspace path environment = readCreateProcessWithExitCode (proc path []){cwd = Just (workspaceRoot workspace), env = Just environment} ""
