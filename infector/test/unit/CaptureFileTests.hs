{-# LANGUAGE OverloadedStrings #-}

{- | The capture file that the wrapper writes and the parent reads, compared with a golden file written by hand from the format's rules.
The golden's run id and fingerprints are literal digits, since the byte layout of the hash's input stays open.
-}
module CaptureFileTests (captureFileTests) where

import Data.Aeson (Key, Value (Array, Object), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Generators (genText)
import Hedgehog (Gen, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CaptureFile (
    CaptureFile (CaptureFile, captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory),
    CaptureFileFailure (EmptyComposition, InvalidCaptureDigest, MalformedCaptureJson, MissingCaptureMember, NegativeSegmentIndex, SetAndComposed, UnknownCaptureFormat, UnknownItemKind, UnsupportedCaptureFormatNumber, WrongCaptureMemberType),
    JsonType (IntegerType, ObjectType, StringType),
    MemberStep (ArrayElement, MemberKey),
    decodeCaptureFile,
    encodeCaptureFile,
 )
import Infector.Core.CaptureProtocol (NameFingerprint (NameFingerprint), RunId (RunId))
import Infector.Core.EnvironmentChange (
    Observation (Observation),
    ObservedChange (ObservedComposed, ObservedSet),
    SearchPathItem (AddedSegment, InheritedSegment, InheritedValue),
    VariableChange (ComposedOf),
 )
import Infector.Core.Report (Report (Report, reportFiles, reportSuites), SuiteRecord (SuiteRecord, suiteEnvironment, suiteExecutable, suiteWorkingDirectory), encodeReport)
import Infector.Protocol.Digest (Digest, digestOf, parseDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)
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
        , testProperty "reads the encoding of every generated capture as that capture" $ property $ do
            capture <- forAll genCapture
            decodeCaptureFile (encodeCaptureFile capture) === Right capture
        , testProperty "encodes the items of a composed variable as the report encodes them under cabal-search-paths" $ property $ do
            capture <- forAll genCapture
            name <- forAll genText
            items <- forAll (Gen.nonEmpty (Range.linear 1 4) genItem)
            let composed = capture{captureObservation = Observation (Map.singleton name (ObservedComposed items)) Set.empty}
                suite = SuiteRecord{suiteExecutable = "/work/layout/layout-test", suiteWorkingDirectory = "/work/layout", suiteEnvironment = Map.singleton name (ComposedOf items)}
                report = Report{reportSuites = Map.singleton "layout:test:layout-test" suite, reportFiles = Map.empty}
            fromCapture <- evalMaybe (memberAt ["composed"] =<< decodeValue (encodeCaptureFile composed))
            fromReport <- evalMaybe (memberAt ["cabal-search-paths"] =<< firstSuite =<< decodeValue (encodeReport report))
            fromCapture === fromReport
        , testCase "writes set names, composed names, and removed fingerprints in their ascending order" $ do
            capture <- exampleCapture
            high <- digest "ff00000000000000"
            low <- digest "00000000000000ff"
            let changes :: Map Text ObservedChange
                changes =
                    Map.fromList
                        [ ("b-set", ObservedSet "2")
                        , ("b-composed", ObservedComposed (InheritedValue :| []))
                        , ("a-set", ObservedSet "1")
                        , ("A-composed", ObservedComposed (InheritedValue :| []))
                        , ("B-set", ObservedSet "0")
                        ]
                bytes = encodeCaptureFile capture{captureObservation = Observation changes (Set.fromList [NameFingerprint high, NameFingerprint low])}
                needles :: [ByteString]
                needles = ["\"B-set\"", "\"a-set\"", "\"b-set\"", "\"A-composed\"", "\"b-composed\"", "\"00000000000000ff\"", "\"ff00000000000000\""]
            orderOfAppearance needles bytes @?= needles
        , testCase "writes every collection when it's empty" $ do
            run <- digest "0123456789abcdef"
            encodeCaptureFile (CaptureFile (RunId run) "/work/layout/layout-test" [] "/work/layout" (Observation Map.empty Set.empty))
                @?= encodeUtf8
                    ( Text.unlines
                        [ "{"
                        , "  \"format\": \"infector-capture\","
                        , "  \"format-number\": 1,"
                        , "  \"run\": \"0123456789abcdef\","
                        , "  \"executable\": \"/work/layout/layout-test\","
                        , "  \"arguments\": [],"
                        , "  \"working-directory\": \"/work/layout\","
                        , "  \"set\": {},"
                        , "  \"composed\": {},"
                        , "  \"removed\": []"
                        , "}"
                        ]
                    )
        , readerTests
        ]
  where
    decodeValue :: ByteString -> Maybe Value
    decodeValue = either (const Nothing) Just . eitherDecodeStrict

    firstSuite :: Value -> Maybe Value
    firstSuite value = do
        Array suites <- memberAt ["suites"] value
        case toList suites of
            [suite] -> Just suite
            _ -> Nothing

    memberAt :: [Key] -> Value -> Maybe Value
    memberAt steps value = case steps of
        [] -> Just value
        step : rest -> case value of
            Object members -> memberAt rest =<< KeyMap.lookup step members
            _ -> Nothing

-- | A capture of generated texts, with set and composed variables of generated names and generated removed fingerprints.
genCapture :: Gen CaptureFile
genCapture = do
    run <- digestOf <$> Gen.bytes (Range.linear 0 8)
    executable <- genText
    arguments <- Gen.list (Range.linear 0 4) genText
    workingDirectory <- genText
    changes <- Gen.map (Range.linear 0 5) ((,) <$> genText <*> genChange)
    removed <- Gen.list (Range.linear 0 4) (digestOf <$> Gen.bytes (Range.linear 0 8))
    pure
        CaptureFile
            { captureRun = RunId run
            , captureExecutable = executable
            , captureArguments = arguments
            , captureWorkingDirectory = workingDirectory
            , captureObservation = Observation changes (Set.fromList (map NameFingerprint removed))
            }
  where
    genChange :: Gen ObservedChange
    genChange = Gen.choice [ObservedSet <$> genText, ObservedComposed <$> Gen.nonEmpty (Range.linear 1 4) genItem]

-- | An item of a composition, with a nonnegative index.
genItem :: Gen SearchPathItem
genItem = Gen.choice [AddedSegment <$> genText, InheritedSegment <$> Gen.int (Range.linear 0 20), pure InheritedValue]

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

{- | The reader's refusals, each of a capture on one line in which one member differs from a valid capture.
The valid capture itself reads, so the reader accepts any layout of the JSON.
-}
readerTests :: TestTree
readerTests =
    testGroup
        "reader"
        [ testCase "reads a valid capture on one line" $ do
            run <- digest "0123456789abcdef"
            decodeCaptureFile (captureWith [])
                @?= Right (CaptureFile (RunId run) "/work/layout/layout-test" [] "/work/layout" (Observation (Map.singleton "PATH" (ObservedComposed (AddedSegment "/x" :| [InheritedValue]))) Set.empty))
        , testCase "refuses bytes that aren't JSON" $ do
            golden <- readToolFixture "capture-files/example.json"
            case decodeCaptureFile (ByteString.take (ByteString.length golden `div` 2) golden) of
                Left (MalformedCaptureJson _) -> pure ()
                result -> assertFailure ("expected malformed JSON with any message, but got " <> show result)
        , refuses "another format" [("format", "\"infector-report\"")] (UnknownCaptureFormat "infector-report")
        , refuses "another format number" [("format-number", "2")] (UnsupportedCaptureFormatNumber 2)
        , refuses "a format number that is a string" [("format-number", "\"1\"")] (WrongCaptureMemberType [MemberKey "format-number"] IntegerType)
        , refuses "a capture without its run id" [("run", "")] (MissingCaptureMember [MemberKey "run"])
        , refuses "a run id in uppercase digits" [("run", "\"0123456789ABCDEF\"")] (InvalidCaptureDigest [MemberKey "run"])
        , refuses "set variables in an array" [("set", "[]")] (WrongCaptureMemberType [MemberKey "set"] ObjectType)
        , refuses "an argument that is a number" [("arguments", "[1]")] (WrongCaptureMemberType [MemberKey "arguments", ArrayElement 0] StringType)
        , refuses "a removed fingerprint that isn't 16 hexadecimal digits" [("removed", "[\"0123\"]")] (InvalidCaptureDigest [MemberKey "removed", ArrayElement 0])
        , refuses
            "a negative index"
            [("composed", "{\"PATH\": [{\"kind\": \"inherited-segment\", \"index\": -1}]}")]
            (NegativeSegmentIndex [MemberKey "composed", MemberKey "PATH", ArrayElement 0, MemberKey "index"])
        , refuses
            "an index that is a string"
            [("composed", "{\"PATH\": [{\"kind\": \"inherited-segment\", \"index\": \"0\"}]}")]
            (WrongCaptureMemberType [MemberKey "composed", MemberKey "PATH", ArrayElement 0, MemberKey "index"] IntegerType)
        , refuses
            "an item of an unknown kind"
            [("composed", "{\"PATH\": [{\"kind\": \"copied\"}]}")]
            (UnknownItemKind [MemberKey "composed", MemberKey "PATH", ArrayElement 0, MemberKey "kind"] "copied")
        , refuses "a composition without an item" [("composed", "{\"PATH\": []}")] (EmptyComposition [MemberKey "composed", MemberKey "PATH"])
        , refuses "a name that is both set and composed" [("set", "{\"PATH\": \"/x\"}")] (SetAndComposed "PATH")
        ]
  where
    refuses :: String -> [(Text, Text)] -> CaptureFileFailure -> TestTree
    refuses description replacements failure = testCase ("refuses " <> description) (decodeCaptureFile (captureWith replacements) @?= Left failure)

{- | A capture on one line whose members follow the writer's order, with these members replaced.
An empty replacement leaves its member out.
-}
captureWith :: [(Text, Text)] -> ByteString
captureWith replacements =
    encodeUtf8 ("{" <> Text.intercalate ", " [quoted key <> ": " <> value | (key, original) <- members, let { value = fromMaybe original (lookup key replacements) }, not (Text.null value)] <> "}")
  where
    members :: [(Text, Text)]
    members =
        [ ("format", "\"infector-capture\"")
        , ("format-number", "1")
        , ("run", "\"0123456789abcdef\"")
        , ("executable", "\"/work/layout/layout-test\"")
        , ("arguments", "[]")
        , ("working-directory", "\"/work/layout\"")
        , ("set", "{}")
        , ("composed", "{\"PATH\": [{\"kind\": \"added\", \"segment\": \"/x\"}, {\"kind\": \"inherited-value\"}]}")
        , ("removed", "[]")
        ]

    quoted :: Text -> Text
    quoted key = "\"" <> key <> "\""

-- | The needles that occur in the bytes, in the order of their first occurrence.
orderOfAppearance :: [ByteString] -> ByteString -> [ByteString]
orderOfAppearance needles bytes = map snd (sortOn fst [(ByteString.length before, needle) | needle <- needles, let (before, after) = ByteString.breakSubstring needle bytes, not (ByteString.null after)])

-- | The digest of 16 literal hexadecimal digits.
digest :: Text -> IO Digest
digest digits = either (\rejection -> assertFailure ("expected a digest, but got " <> show rejection)) pure (parseDigest digits)
