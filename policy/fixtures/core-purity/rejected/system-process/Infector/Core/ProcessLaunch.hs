module Infector.Core.ProcessLaunch (runSuite) where

import System.Process (callProcess)

runSuite :: FilePath -> IO ()
runSuite suite = callProcess suite []
