module Main (main) where

import Local (different, swappedName)
import Prelude (Bool, IO, print)
import qualified Prelude as One (Bool(True))
import qualified Prelude as P

picked :: Bool
picked = One.True

main :: IO ()
main = do
    print (picked, different, swappedName)
    print (P.False {})
