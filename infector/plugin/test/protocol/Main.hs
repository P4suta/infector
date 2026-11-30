-- | The fast tests of the plugin's pure protocol: digests, mutant identity, the manifest encoder, and the session file.
module Main (main) where

import DigestTests (digestTests)
import FingerprintDigestTests (fingerprintDigestTests)
import FixedSeed (fixedSeed)
import ManifestTests (manifestTests)
import MutantIdentityTests (mutantIdentityTests)
import RelativeSourcePathTests (relativeSourcePathTests)
import SessionTests (sessionTests)
import SourceTreeDigestTests (sourceTreeDigestTests)
import Test.Tasty (adjustOption, defaultMain, testGroup)

main :: IO ()
main = defaultMain . adjustOption fixedSeed $ testGroup "infector-plugin" [digestTests, fingerprintDigestTests, sourceTreeDigestTests, mutantIdentityTests, relativeSourcePathTests, sessionTests, manifestTests]
