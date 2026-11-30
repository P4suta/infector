{-# LANGUAGE OverloadedStrings #-}

-- | The digest of a fingerprint that "GHC.Fingerprint" computed, against the system @md5@ tool and against 'digestOf'.
module FingerprintDigestTests (fingerprintDigestTests) where

import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Text qualified as Text
import Foreign.Ptr (castPtr)
import GHC.Fingerprint (Fingerprint (Fingerprint), fingerprintData)
import Hedgehog (Property, evalIO, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.Digest (digestOf, fingerprintDigest, renderDigest)
import Numeric (showHex)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

fingerprintDigestTests :: TestTree
fingerprintDigestTests =
    testGroup
        "fingerprintDigest"
        [ testCase "renders the fingerprint whose words md5 prints for abc as the first 16 of those digits" $
            renderDigest (fingerprintDigest (Fingerprint 0x900150983cd24fb0 0xd6963f7d28e17f72)) @?= "900150983cd24fb0"
        , testCase "keeps the two leading zero digits of the first word that md5 prints for 168" $
            renderDigest (fingerprintDigest (Fingerprint 0x006f52e9102a8d3b 0xe2fe5614f42ba989)) @?= "006f52e9102a8d3b"
        , testProperty "renders the first word of every fingerprint as 16 lowercase hexadecimal digits and ignores the second word" rendersFirstWord
        , testProperty "equals digestOf for the fingerprint that GHC.Fingerprint computes over the same bytes" agreesWithDigestOf
        ]

rendersFirstWord :: Property
rendersFirstWord = property $ do
    first <- forAll (Gen.word64 Range.constantBounded)
    second <- forAll (Gen.word64 Range.constantBounded)
    renderDigest (fingerprintDigest (Fingerprint first second)) === Text.justifyRight 16 '0' (Text.pack (showHex first ""))

agreesWithDigestOf :: Property
agreesWithDigestOf = property $ do
    bytes <- forAll (Gen.bytes (Range.linear 0 256))
    fingerprint <- evalIO (unsafeUseAsCStringLen bytes (\(start, size) -> fingerprintData (castPtr start) size))
    fingerprintDigest fingerprint === digestOf bytes
