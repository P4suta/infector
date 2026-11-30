module Infector.Core.ForkedWorker (startWorker) where

import Control.Concurrent (ThreadId, forkIO)

startWorker :: IO () -> IO ThreadId
startWorker = forkIO
