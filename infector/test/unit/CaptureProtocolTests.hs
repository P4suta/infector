{-# LANGUAGE OverloadedStrings #-}

{- | The pure protocol between the parent and the wrapper: the salt, the run id, the fingerprints, the segments, the snapshot, the inherited list, and cabal's environment.
Every environment here is synthetic, and no test reads the environment of the process.
-}
module CaptureProtocolTests (captureProtocolTests) where

import Data.ByteString qualified as ByteString
import Data.Maybe (isJust)
import Hedgehog (evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CaptureProtocol (
    Salt,
    SaltRejection (MalformedSalt),
    parseSalt,
    renderSalt,
    saltFromBytes,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

captureProtocolTests :: TestTree
captureProtocolTests =
    testGroup
        "capture protocol"
        [ saltTests
        ]

-- | The salt from its 16 bytes, its rendering, and its strict parser.
saltTests :: TestTree
saltTests =
    testGroup
        "salt"
        [ testCase "accepts exactly 16 bytes" $
            [(count, isJust (saltFromBytes (ByteString.replicate count 7))) | count <- [0, 15, 16, 17, 32]]
                @?= [(0, False), (15, False), (16, True), (17, False), (32, False)]
        , testCase "renders the bytes in order as 32 lowercase hexadecimal digits" $ do
            salt <- saltOf ([0 .. 14] <> [255])
            renderSalt salt @?= "000102030405060708090a0b0c0d0eff"
        , testProperty "reads every rendered salt as that salt" $ property $ do
            salt <- evalMaybe . saltFromBytes =<< forAll (Gen.bytes (Range.singleton 16))
            parseSalt (renderSalt salt) === Right salt
        , testCase "refuses the empty text and every malformed one" $
            [(text, parseSalt text) | text <- malformed]
                @?= [(text, Left MalformedSalt) | text <- malformed]
        ]
  where
    malformed :: [String]
    malformed =
        [ ""
        , replicate 31 '0'
        , replicate 33 '0'
        , replicate 32 'A'
        , replicate 32 'g'
        , ' ' : replicate 31 '0'
        , replicate 32 '0' <> "\n"
        , replicate 30 '0' <> "0x"
        ]

-- | The salt of these bytes, which must be 16.
saltOf :: [Integer] -> IO Salt
saltOf bytes = maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack (map fromInteger bytes)))
