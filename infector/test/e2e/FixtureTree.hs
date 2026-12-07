-- | Scratch copies of fixture projects and digests of the files in a project tree.
module FixtureTree (
    copyFixture,
    writeHackageProject,
    TreeDigest,
    digestTree,
    describeTreeChanges,
) where

import Data.Foldable (for_)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import GHC.Fingerprint (Fingerprint, getFileHash)
import System.Directory (copyFile, createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

-- | Writes a single-package project with a pinned Hackage index for fixtures that depend on test libraries.
writeHackageProject :: FilePath -> IO ()
writeHackageProject project = writeFile (project </> "cabal.project") "packages: .\nindex-state: 2026-11-30T10:13:29Z\n"

-- | The digest of every file of a tree, keyed by its path relative to the tree's root.
type TreeDigest :: Type
type TreeDigest = Map FilePath Fingerprint

-- | Copies a fixture project into a directory, leaving out the build directories that a run in the repository may have left.
copyFixture :: FilePath -> FilePath -> IO ()
copyFixture fixture destination = do
    createDirectoryIfMissing True destination
    entries <- listDirectory fixture
    for_ (filter (`notElem` buildDirectories) entries) $ \entry ->
        copyTree (fixture </> entry) (destination </> entry)
  where
    buildDirectories :: [FilePath]
    buildDirectories = ["dist-newstyle", "dist-infector"]

copyTree :: FilePath -> FilePath -> IO ()
copyTree source destination = do
    isDirectory <- doesDirectoryExist source
    if isDirectory
        then do
            createDirectory destination
            entries <- listDirectory source
            for_ entries $ \entry -> copyTree (source </> entry) (destination </> entry)
        else copyFile source destination

-- | Digests every file below a root, except below the named entries of the root itself.
digestTree :: [FilePath] -> FilePath -> IO TreeDigest
digestTree excluded root = do
    entries <- filter (`notElem` excluded) <$> listDirectory root
    files <- concat <$> traverse filesBelow entries
    Map.fromList <$> traverse (\path -> (path,) <$> getFileHash (root </> path)) files
  where
    filesBelow :: FilePath -> IO [FilePath]
    filesBelow path = do
        isFile <- doesFileExist (root </> path)
        if isFile
            then pure [path]
            else concat <$> (traverse (filesBelow . (path </>)) =<< listDirectory (root </> path))

-- | One line for each file that the later digest adds, removes, or changes.
describeTreeChanges :: TreeDigest -> TreeDigest -> [String]
describeTreeChanges before after =
    ["added " <> path | path <- Map.keys (Map.difference after before)]
        <> ["removed " <> path | path <- Map.keys (Map.difference before after)]
        <> ["changed " <> path | (path, changed) <- Map.toList (Map.intersectionWith (/=) before after), changed]
