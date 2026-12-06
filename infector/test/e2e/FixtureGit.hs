module FixtureGit (isolateFixtureRepositories) where

import System.Environment (unsetEnv)
import System.Process (readProcess)

-- | Release the invoking hook's repository and index before starting fixture workers.
isolateFixtureRepositories :: IO ()
isolateFixtureRepositories = mapM_ unsetEnv . lines =<< readProcess "git" ["rev-parse", "--local-env-vars"] ""
