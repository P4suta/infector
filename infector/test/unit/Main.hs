-- | The fast tests of the command-line tool's pure core.
module Main (main) where

import FixedSeed (fixedSeed)
import ManifestFileTests (manifestFileTests)
import Test.Tasty (adjustOption, defaultMain, testGroup)

main :: IO ()
main = defaultMain . adjustOption fixedSeed $ testGroup "infector" [manifestFileTests]
