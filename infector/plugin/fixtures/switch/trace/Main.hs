module Main (main) where

import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (throwIO)
import Control.Monad (void)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (CInt))
import System.Environment (lookupEnv)
import System.IO (IOMode (WriteMode), withFile)
import Traced (branched, repeated, taken)

foreign import ccall unsafe "unlink" unlink :: CString -> IO CInt

main :: IO ()
main = do
    held <- lookupEnv "FIXTURE_HELD"
    case held of
        Nothing -> exercise
        Just path -> withFile path WriteMode $ \_ -> do
            done <- newEmptyMVar
            _ <- forkFinally exercise (putMVar done)
            takeMVar done >>= either throwIO pure

-- Evaluates repeated once, removes the file that FIXTURE_REMOVE names if it holds a path, and then evaluates repeated a thousand times more.
exercise :: IO ()
exercise = do
    putStrLn ("taken: " <> show (taken 41))
    putStrLn ("branched: " <> show (branched 5))
    putStrLn ("repeated once: " <> show (repeated 0))
    removed <- lookupEnv "FIXTURE_REMOVE"
    case removed of
        Just path | not (null path) -> void (withCString path unlink)
        _ -> pure ()
    putStrLn ("repeated many: " <> show (sum (map repeated [1 .. 1000])))
