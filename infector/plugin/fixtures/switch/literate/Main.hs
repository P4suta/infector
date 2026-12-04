module Main (main) where

import Bird (adjacent, step)
import Latex (over)
import LiterateCpp (shift, total)

main :: IO ()
main = do
    print (step 3)
    print [over 5 5, over 6 5]
    print (shift 5, total [2, 3])
    print (adjacent 6)
