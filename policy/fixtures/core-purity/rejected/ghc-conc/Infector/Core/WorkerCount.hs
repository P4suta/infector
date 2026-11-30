module Infector.Core.WorkerCount (workerCount) where

import GHC.Conc (getNumCapabilities)

workerCount :: IO Int
workerCount = getNumCapabilities
