module Infector.Core.EarlyExit (abandon) where

import System.Exit (exitFailure)

abandon :: IO a
abandon = exitFailure
