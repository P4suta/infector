-- | The fast tests of the plugin's pure protocol: digests, mutant identity, the manifest encoder and its codes, the session file, and the text of a source span.
module Main (main) where

import DigestTests (digestTests)
import FingerprintDigestTests (fingerprintDigestTests)
import FixedSeed (fixedSeed)
import ManifestTests (manifestTests)
import MutantIdentityTests (mutantIdentityTests)
import ReasonCodeTests (reasonCodeTests)
import RelativeSourcePathTests (relativeSourcePathTests)
import SessionTests (sessionTests)
import SourceTextTests (sourceTextTests)
import SourceTreeDigestTests (sourceTreeDigestTests)
import Test.Tasty (adjustOption, defaultMain, testGroup)

main :: IO ()
main =
    defaultMain . adjustOption fixedSeed $
        testGroup "infector-plugin" [digestTests, fingerprintDigestTests, sourceTreeDigestTests, mutantIdentityTests, relativeSourcePathTests, sessionTests, manifestTests, reasonCodeTests, sourceTextTests]
