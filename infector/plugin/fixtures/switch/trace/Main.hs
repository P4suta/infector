module Main (main) where

import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (CInt))
import System.Environment (lookupEnv)
import Traced (branched, repeated, taken)

foreign import ccall unsafe "unlink" unlink :: CString -> IO CInt

-- Evaluates repeated once, removes the file that FIXTURE_REMOVE names if it holds a path, and then evaluates repeated a thousand times more.
main :: IO ()
main = do
    putStrLn ("taken: " <> show (taken 41))
    putStrLn ("branched: " <> show (branched 5))
    putStrLn ("repeated once: " <> show (repeated 0))
    removed <- lookupEnv "FIXTURE_REMOVE"
    case removed of
        Just path | not (null path) -> withCString path unlink >> pure ()
        _ -> pure ()
    putStrLn ("repeated many: " <> show (sum (map repeated [1 .. 1000])))
