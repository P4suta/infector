module Infector.Core.ArgumentReader (requestedModules) where

import System.Environment (getArgs)

requestedModules :: IO [String]
requestedModules = getArgs
