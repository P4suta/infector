{- | The one lock of the contract suite's process, which every test action holds while it starts a child process or swaps the process's own standard input.
A child inherits the descriptors that exist at its start, so a swap of descriptor 0 during another test's start would reach that other test's child.
The lock serializes the two kinds of action, so a run of the suite with more than one test thread can't interleave them.
-}
module ProcessLock (exclusively) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import System.IO.Unsafe (unsafePerformIO)

-- | The lock itself, one for the whole process.
processLock :: MVar ()
processLock = unsafePerformIO (newMVar ())
{-# NOINLINE processLock #-}

-- | Runs an action that starts a child process or swaps a descriptor of the process while it holds the lock.
exclusively :: IO a -> IO a
exclusively action = withMVar processLock (const action)
