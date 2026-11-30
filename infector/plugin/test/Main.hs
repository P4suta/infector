-- | The fast tests of the plugin's pure protocol: mutant identity, the manifest encoder, and the session file.
module Main (main) where

import DigestTests (digestTests)
import MutantIdentityTests (mutantIdentityTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = defaultMain (testGroup "infector-plugin" [digestTests, mutantIdentityTests])
