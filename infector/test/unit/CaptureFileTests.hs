{-# LANGUAGE OverloadedStrings #-}

{- | The capture file that the wrapper writes and the parent reads, compared with a golden file written by hand from the format's rules.
The golden's run id and fingerprints are literal digits, since the byte layout of the hash's input stays open.
-}
module CaptureFileTests (captureFileTests) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Core.CaptureFile (CaptureFile (CaptureFile, captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory), decodeCaptureFile, encodeCaptureFile)
import Infector.Core.CaptureProtocol (NameFingerprint (NameFingerprint), RunId (RunId))
import Infector.Core.EnvironmentChange (
    Observation (Observation),
    ObservedChange (ObservedComposed, ObservedSet),
    SearchPathItem (AddedSegment, InheritedSegment, InheritedValue),
 )
import Infector.Protocol.Digest (Digest, parseDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import ToolFixtures (readToolFixture)

captureFileTests :: TestTree
captureFileTests =
    testGroup
        "capture file"
        [ testCase "encodes the example capture as the golden file infector/fixtures/capture-files/example.json" $ do
            golden <- readToolFixture "capture-files/example.json"
            capture <- exampleCapture
            encodeCaptureFile capture @?= golden
        , testCase "reads the golden file as the example capture" $ do
            golden <- readToolFixture "capture-files/example.json"
            capture <- exampleCapture
            decodeCaptureFile golden @?= Right capture
        ]

-- | A capture with two set variables, two composed variables with all three types of items, and two removed fingerprints, all given out of their order.
exampleCapture :: IO CaptureFile
exampleCapture = do
    run <- digest "0123456789abcdef"
    later <- digest "a1b2c3d4e5f60718"
    earlier <- digest "1f2e3d4c5b6a7980"
    pure
        CaptureFile
            { captureRun = RunId run
            , captureExecutable = buildDirectory <> "/t/layout-test/build/layout-test/layout-test"
            , captureArguments = ["--hide-successes", "--pattern=/layout/"]
            , captureWorkingDirectory = "/work/layout"
            , captureObservation =
                Observation
                    ( Map.fromList
                        [ ("layout_datadir", ObservedSet "/work/layout/.")
                        , ("XDG_DATA_DIRS", ObservedComposed (AddedSegment "/work/layout/share" :| [InheritedSegment 0, InheritedSegment 2]))
                        , ("HASKELL_DIST_DIR", ObservedSet "dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0/t/layout-test")
                        , ("PATH", ObservedComposed (AddedSegment (buildDirectory <> "/x/layout-tool/build/layout-tool") :| [InheritedValue]))
                        ]
                    )
                    (Set.fromList [NameFingerprint later, NameFingerprint earlier])
            }
  where
    buildDirectory :: Text
    buildDirectory = "/work/layout/dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0"

-- | The digest of 16 literal hexadecimal digits.
digest :: Text -> IO Digest
digest digits = either (\rejection -> assertFailure ("expected a digest, but got " <> show rejection)) pure (parseDigest digits)
