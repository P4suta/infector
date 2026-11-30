module Infector.Core.BackdoorEffect (cachedLimit) where

import GHC.IO (unsafePerformIO)

{-# NOINLINE cachedLimit #-}
cachedLimit :: Int
cachedLimit = unsafePerformIO (pure 100)
