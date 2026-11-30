module Infector.Core.HiddenEffect (cachedLimit) where

import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE cachedLimit #-}
cachedLimit :: Int
cachedLimit = unsafePerformIO (pure 100)
