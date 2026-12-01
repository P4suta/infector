{-# LANGUAGE OverloadedStrings #-}

{- | The only ways that the contract suite starts @infector run@ as a whole executable: one helper and a sibling with a broken standard error.
The program derives every path that it writes from its working directory, so a wrong working directory could reach outside the test's own tree.
Each helper refuses a working directory that sits less than two levels below the per-test root.
It checks the path as given and again after its links.
Both helpers make the same check, and the process gets exactly the stated environment, holds the process-wide lock, and has a deadline.
Its standard input is a regular file of the per-test root with a known line, so a cabal that inherited it would read a byte at once.
The helpers start infector with the default disposition of the broken-pipe signal, and the whole runs rely on that.
Their stand-ins check that disposition, and a usage error into a broken pipe ended infector by that signal on macOS, which shows the default there.
-}
module InfectorRun (
    runInfector,
    runInfectorWithBrokenError,
    deepEnough,
) where

import Control.Monad (unless)
import Data.ByteString qualified as ByteString
import Data.List (stripPrefix)
import ExactEnvironment (Run, runExactlyFrom, runExactlyIntoClosedPipe)
import System.Directory (canonicalizePath)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Tasty.HUnit (assertFailure)

{- | Runs @infector@ at this path in this working directory with these arguments and exactly this environment.
The working directory must sit at least two levels below the per-test root, and so must its canonical path.
A run that passes its deadline of two minutes fails the test, and the deadline ends the process.
-}
runInfector :: FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runInfector = checkedRun runExactlyFrom

{- | Runs @infector@ as 'runInfector' does, with the same checks, the same environment, the lock, and the deadline.
Its standard error is a pipe whose reading end closed before the start, so no write to it can succeed, and the run's standard error is empty.
A run that should test that standard error must never reach cabal, so nothing else writes to the broken stream.
-}
runInfectorWithBrokenError :: FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runInfectorWithBrokenError = checkedRun runExactlyIntoClosedPipe

-- | Runs @infector@ through this way of starting it, after the check of the working directory's depth and with the input file and the deadline.
checkedRun :: (FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run) -> FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
checkedRun start infector root workingDirectory arguments environment = do
    canonical <- canonicalizePath workingDirectory
    unless (deepEnough root workingDirectory && deepEnough root canonical) $
        assertFailure "the working directory of infector run must sit at least two levels below the per-test root"
    let input = root </> "standard-input"
    ByteString.writeFile input "infector's own standard input\n"
    timeout (120 * 1000000) (start input infector workingDirectory arguments environment)
        >>= maybe (assertFailure "infector run passed its deadline of two minutes") pure

{- | Whether a path sits at least two levels below a root, both absolute and spelled without @.@, @..@, or empty segments.
A path outside the root, a path one level below it, and a path with such a segment all fail the check.
-}
deepEnough :: FilePath -> FilePath -> Bool
deepEnough root path = case stripPrefix (root <> "/") path of
    Nothing -> False
    Just below -> length (segments below) >= 2 && all (`notElem` ["", ".", ".."]) (segments below) && take 1 root == "/"
  where
    segments :: FilePath -> [FilePath]
    segments remaining = case break (== '/') remaining of
        (segment, []) -> [segment]
        (segment, _ : rest) -> segment : segments rest
