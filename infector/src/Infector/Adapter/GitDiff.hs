module Infector.Adapter.GitDiff (changedLines) where

import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text qualified as Text
import Infector.Protocol.MutantIdentity (SourcePath, renderSourcePath)
import System.Exit (ExitCode (ExitSuccess))
import System.Process (CreateProcess (cwd), proc, readCreateProcessWithExitCode)
import Text.Read (readMaybe)

-- | Resolve the revision once so that all paths compare with the same commit.
changedLines :: FilePath -> String -> [SourcePath] -> IO (Maybe (Map SourcePath [(Int, Int)]))
changedLines root reference paths = do
    (status, output, _) <- git ["rev-parse", "--verify", "--end-of-options", reference <> "^{commit}"]
    case (status, lines output) of
        (ExitSuccess, [commit]) -> Just . Map.fromList <$> traverse (rangesFor commit) paths
        _ -> pure Nothing
  where
    git arguments = readCreateProcessWithExitCode ((proc "git" ("--literal-pathspecs" : arguments)){cwd = Just root}) ""
    checked arguments = do
        (status, output, _) <- git arguments
        if status == ExitSuccess then pure output else ioError (userError "could not read Git changes")
    rangesFor commit path = do
        let file = Text.unpack (renderSourcePath path)
        untracked <- checked ["ls-files", "--others", "--exclude-standard", "-z", "--", file]
        ranges <-
            if null untracked
                then do
                    patch <- checked ["diff", "--text", "--no-renames", "--no-color", "--no-ext-diff", "--no-textconv", "--unified=0", "--inter-hunk-context=0", commit, "--", file]
                    maybe (ioError (userError "invalid Git hunk header")) (pure . catMaybes) (traverse newRange [words header | line <- lines patch, Just header <- [stripPrefix "@@ " line]])
                else pure [(1, maxBound)]
        pure (path, ranges)

-- | A deletion-only hunk has no line on the working tree side.
newRange :: [String] -> Maybe (Maybe (Int, Int))
newRange (_ : ('+' : range) : "@@" : _) = do
    let (startText, suffix) = break (== ',') range
    start <- readMaybe startText
    count <- case suffix of
        [] -> Just 1
        ',' : size -> readMaybe size
        _ -> Nothing
    pure (if count == 0 then Nothing else Just (start, start + count - 1))
newRange _ = Nothing
