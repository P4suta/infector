module Infector.Core.BoundedRun (withinDeadline) where

import System.Timeout (timeout)

withinDeadline :: Int -> IO a -> IO (Maybe a)
withinDeadline = timeout
