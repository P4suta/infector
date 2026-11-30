-- | The end-to-end suite, which holds no test yet.
module Main (main) where

import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = defaultMain (testGroup "infector-e2e" [])
