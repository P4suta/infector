module Infector.Core.CallbackRelease (releaseCallback) where

import Foreign.Ptr (FunPtr, freeHaskellFunPtr)

releaseCallback :: FunPtr (IO ()) -> IO ()
releaseCallback = freeHaskellFunPtr
