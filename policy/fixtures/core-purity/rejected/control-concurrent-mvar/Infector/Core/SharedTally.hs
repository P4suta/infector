module Infector.Core.SharedTally (newTally) where

import Control.Concurrent.MVar (MVar, newMVar)

newTally :: IO (MVar Int)
newTally = newMVar 0
