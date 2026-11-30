{- | The compile-based tests of the plugin, which run GHC in this process through the @ghc@ library.
The suite refuses to start unless it runs in the plugin package directory with the GHC that compiled it.
-}
module Main (main) where

import FatalFailureTests (fatalFailureTests)
import Harness.Session (newHarness)
import HarnessTests (harnessTests)
import ManifestTests (manifestTests)
import ModuleIdentityTests (moduleIdentityTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = do
    harness <- newHarness
    defaultMain $
        testGroup
            "infector-plugin compile"
            [ harnessTests harness
            , manifestTests harness
            , moduleIdentityTests harness
            , fatalFailureTests harness
            ]
