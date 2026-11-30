-- | The fast tests of the plugin's pure protocol: mutant identity, the manifest encoder, and the session file.
module Main (main) where

import Control.Applicative ((<|>))
import DigestTests (digestTests)
import FingerprintDigestTests (fingerprintDigestTests)
import Hedgehog.Internal.Property (Skip (SkipNothing))
import Hedgehog.Internal.Seed qualified as Seed
import ManifestTests (manifestTests)
import MutantIdentityTests (mutantIdentityTests)
import SessionTests (sessionTests)
import SourceTreeDigestTests (sourceTreeDigestTests)
import Test.Tasty (adjustOption, defaultMain, testGroup)
import Test.Tasty.Hedgehog (HedgehogReplay (HedgehogReplay))

main :: IO ()
main = defaultMain . adjustOption fixedSeed $ testGroup "infector-plugin" [digestTests, fingerprintDigestTests, sourceTreeDigestTests, mutantIdentityTests, sessionTests, manifestTests]

{- | Starts every property from one fixed seed, so each run checks the same cases.
A token given with @--hedgehog-replay@ takes precedence, and each failure prints the token that reproduces it.
-}
fixedSeed :: HedgehogReplay -> HedgehogReplay
fixedSeed (HedgehogReplay given) = HedgehogReplay (given <|> Just (SkipNothing, Seed.from 20261130))
