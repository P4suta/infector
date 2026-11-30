module Infector.Core.MutableCounter (countKilled) where

import Data.IORef (IORef, modifyIORef')

countKilled :: IORef Int -> IO ()
countKilled counter = modifyIORef' counter succ
