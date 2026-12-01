{-# LANGUAGE OverloadedStrings #-}

{- | The capture file that the wrapper writes and the parent reads, compared with a golden file written by hand from the format's rules.
The golden's run id and fingerprints are literal digits, since the byte layout of the hash's input stays open.
-}
module CaptureFileTests (captureFileTests) where

import CompositionExamples (genComposition, observedComposed)
import Control.Monad (when)
import Data.Aeson (Key, Value (Array, Object), eitherDecodeStrict, encode)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Generators (genText)
import Hedgehog (Gen, evalEither, evalIO, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CaptureFile (
    CaptureFile (CaptureFile, captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory),
    CaptureFileFailure (InvalidCaptureDigest, InvalidComposition, MalformedCaptureJson, MissingCaptureMember, NonCanonicalCapture, SetAndComposed, UnknownCaptureFormat, UnknownItemKind, UnsupportedCaptureFormatNumber, WrongCaptureMemberType),
    JsonType (ArrayType, IntegerType, ObjectType, StringType),
    MemberStep (ArrayElement, MemberKey),
    decodeCaptureFile,
    encodeCaptureFile,
 )
import Infector.Core.CaptureProtocol (NameFingerprint (NameFingerprint), RunId (RunId))
import Infector.Core.EnvironmentChange (
    CompositionDefect (NegativeIndex, NoInheritedItem, NoItem),
    Observation (Observation, observedChanges),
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
            generated <- forAll genComposition
            let composed = capture{captureObservation = Observation (Map.singleton name (ObservedComposed generated)) Set.empty}
                suite = SuiteRecord{suiteExecutable = "/work/layout/layout-test", suiteWorkingDirectory = "/work/layout", suiteEnvironment = Map.singleton name (ComposedOf generated)}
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
                        , ("b-composed", observedComposed (InheritedValue :| []))
                        , ("a-set", ObservedSet "1")
                        , ("A-composed", observedComposed (InheritedValue :| []))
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
    genChange = Gen.choice [ObservedSet <$> genText, ObservedComposed <$> genComposition]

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
                        , ("XDG_DATA_DIRS", observedComposed (AddedSegment "/work/layout/share" :| [InheritedSegment 0, InheritedSegment 2]))
                        , ("HASKELL_DIST_DIR", ObservedSet "dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0/t/layout-test")
                        , ("PATH", observedComposed (AddedSegment (buildDirectory <> "/x/layout-tool/build/layout-tool") :| [InheritedValue]))
                        ]
                    )
                    (Set.fromList [NameFingerprint later, NameFingerprint earlier])
            }
  where
    buildDirectory :: Text
    buildDirectory = "/work/layout/dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0"

{- | The reader's refusals, each of the golden file with one edit, so the edit is the file's only defect.
The reader accepts exactly the writer's image, so every other layout of the same value fails at its first differing byte.
-}
readerTests :: TestTree
readerTests =
    testGroup
        "reader"
        [ testCase "refuses bytes that aren't JSON" $ do
            golden <- readToolFixture "capture-files/example.json"
            decodeCaptureFile (ByteString.take (ByteString.length golden `div` 2) golden) @?= Left MalformedCaptureJson
        , testProperty "holds no character of a set value in the failure for bytes corrupted inside that value" $ property $ do
            capture <- evalIO exampleCapture
            value <- forAll (Gen.text (Range.linear 4 24) (Gen.element secretCharacters))
            let observation = captureObservation capture
                bytes = encodeCaptureFile capture{captureObservation = observation{observedChanges = Map.insert "layout_datadir" (ObservedSet value) (observedChanges observation)}}
                start = ByteString.length (fst (ByteString.breakSubstring (encodeUtf8 ("\"" <> value <> "\"")) bytes)) + 1
            offset <- forAll (Gen.int (Range.constant 0 (Text.length value)))
            corruption <- forAll (Gen.element [Just "\"", Just "\SOH", Just "\\q", Nothing])
            let (before, after) = ByteString.splitAt (start + offset) bytes
            found <- evalEither (either Right Left (decodeCaptureFile (maybe before (\inserted -> before <> inserted <> after) corruption)))
            filter (`elem` secretCharacters) (show found) === ""
        , testCase "refuses a top-level value that isn't an object, also an array that holds the golden capture" $ do
            golden <- readToolFixture "capture-files/example.json"
            [decodeCaptureFile bytes | bytes <- ["[]\n", "\"infector-capture\"\n", "[\n" <> golden <> "]\n"]] @?= replicate 3 (Left (WrongCaptureMemberType [] ObjectType))
        , refusesEdit "a capture without its format" "  \"format\": \"infector-capture\",\n" "" (const (MissingCaptureMember [MemberKey "format"]))
        , refusesEdit "a format that isn't a string" "\"format\": \"infector-capture\"" "\"format\": 1" (const (WrongCaptureMemberType [MemberKey "format"] StringType))
        , refusesEdit "another format" "\"format\": \"infector-capture\"" "\"format\": \"infector-report\"" (const UnknownCaptureFormat)
        , refusesEdit "another format number" "\"format-number\": 1," "\"format-number\": 2," (const (UnsupportedCaptureFormatNumber 2))
        , refusesEdit "a format number that is a string" "\"format-number\": 1," "\"format-number\": \"1\"," (const (WrongCaptureMemberType [MemberKey "format-number"] IntegerType))
        , refusesEdit "the format number 1.0 at the byte after its integer part" "\"format-number\": 1," "\"format-number\": 1.0," (NonCanonicalCapture . (+ 18) . offsetOf "\"format-number\": 1,")
        , refusesEdit "the format number 1e0 at the byte after its integer part" "\"format-number\": 1," "\"format-number\": 1e0," (NonCanonicalCapture . (+ 18) . offsetOf "\"format-number\": 1,")
        , refusesEdit "a set value that isn't a string" "    \"layout_datadir\": \"/work/layout/.\"" "    \"layout_datadir\": 1" (const (WrongCaptureMemberType [MemberKey "set", MemberKey "layout_datadir"] StringType))
        , refusesEdit "a composed value that isn't an array" pathMember "    \"PATH\": {}," (const (WrongCaptureMemberType [MemberKey "composed", MemberKey "PATH"] ArrayType))
        , refusesEdit "a capture without its run id" "  \"run\": \"0123456789abcdef\",\n" "" (const (MissingCaptureMember [MemberKey "run"]))
        , refusesEdit "a run id in uppercase digits" "\"run\": \"0123456789abcdef\"" "\"run\": \"0123456789ABCDEF\"" (const (InvalidCaptureDigest [MemberKey "run"]))
        , refusesEdit "set variables in an array" setMember "  \"set\": []," (const (WrongCaptureMemberType [MemberKey "set"] ObjectType))
        , refusesEdit "an argument that is a number" "    \"--hide-successes\"," "    1," (const (WrongCaptureMemberType [MemberKey "arguments", ArrayElement 0] StringType))
        , refusesEdit
            "a removed fingerprint that isn't 16 hexadecimal digits"
            "\"1f2e3d4c5b6a7980\""
            "\"1f2e\""
            (const (InvalidCaptureDigest [MemberKey "removed", ArrayElement 0]))
        , refusesEdit "a negative index" "\"index\": 0" "\"index\": -1" (const (InvalidComposition [MemberKey "composed", MemberKey "XDG_DATA_DIRS"] (NegativeIndex 1)))
        , refusesEdit
            "an index that is a string"
            "\"index\": 0"
            "\"index\": \"0\""
            (const (WrongCaptureMemberType [MemberKey "composed", MemberKey "XDG_DATA_DIRS", ArrayElement 1, MemberKey "index"] IntegerType))
        , refusesEdit
            "an item of an unknown kind beside an inherited item"
            "        \"kind\": \"inherited-segment\",\n        \"index\": 0"
            "        \"kind\": \"copied\",\n        \"index\": 0"
            (const (UnknownItemKind [MemberKey "composed", MemberKey "XDG_DATA_DIRS", ArrayElement 1, MemberKey "kind"]))
        , refusesEdit
            "an added item without its segment"
            "        \"kind\": \"added\",\n        \"segment\": \"/work/layout/share\""
            "        \"kind\": \"added\""
            (const (MissingCaptureMember [MemberKey "composed", MemberKey "XDG_DATA_DIRS", ArrayElement 0, MemberKey "segment"]))
        , refusesEdit
            "an inherited segment without its index"
            "        \"kind\": \"inherited-segment\",\n        \"index\": 2"
            "        \"kind\": \"inherited-segment\""
            (const (MissingCaptureMember [MemberKey "composed", MemberKey "XDG_DATA_DIRS", ArrayElement 2, MemberKey "index"]))
        , refusesEdit
            "an item that isn't an object"
            "      {\n        \"kind\": \"inherited-value\"\n      }"
            "      \"inherited-value\""
            (const (WrongCaptureMemberType [MemberKey "composed", MemberKey "PATH", ArrayElement 1] ObjectType))
        , refusesEdit
            "an item that isn't an object at the start of its composition, which a reader that skips items would accept"
            "      {\n        \"kind\": \"added\",\n        \"segment\": \"/work/layout/share\"\n      }"
            "      \"added\""
            (const (WrongCaptureMemberType [MemberKey "composed", MemberKey "XDG_DATA_DIRS", ArrayElement 0] ObjectType))
        , refusesEdit
            "an item without its kind"
            "      {\n        \"kind\": \"inherited-value\"\n      }"
            "      {}"
            (const (MissingCaptureMember [MemberKey "composed", MemberKey "PATH", ArrayElement 1, MemberKey "kind"]))
        , refusesEdit
            "an item whose kind isn't a string"
            "        \"kind\": \"inherited-value\""
            "        \"kind\": 1"
            (const (WrongCaptureMemberType [MemberKey "composed", MemberKey "PATH", ArrayElement 1, MemberKey "kind"] StringType))
        , refusesEdit
            "removed fingerprints in an object"
            "  \"removed\": [\n    \"1f2e3d4c5b6a7980\",\n    \"a1b2c3d4e5f60718\"\n  ]"
            "  \"removed\": {}"
            (const (WrongCaptureMemberType [MemberKey "removed"] ArrayType))
        , refusesEdit "a composition without an item" pathMember "    \"PATH\": []," (const (InvalidComposition [MemberKey "composed", MemberKey "PATH"] NoItem))
        , refusesEdit
            "a composition of added items alone, which the wrapper never writes"
            "        \"kind\": \"inherited-value\""
            "        \"kind\": \"added\",\n        \"segment\": \"/work/layout/other\""
            (const (InvalidComposition [MemberKey "composed", MemberKey "PATH"] NoInheritedItem))
        , refusesEdit
            "a name that is both set and composed"
            "    \"HASKELL_DIST_DIR\": \"dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0/t/layout-test\","
            "    \"HASKELL_DIST_DIR\": \"dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0/t/layout-test\",\n    \"PATH\": \"/x\","
            (const (SetAndComposed "PATH"))
        , testCase "refuses the golden capture in compact JSON at its second byte" $ do
            golden <- readToolFixture "capture-files/example.json"
            value <- either (\problem -> assertFailure ("expected the golden file to parse, but " <> problem)) pure (eitherDecodeStrict golden :: Either String Value)
            decodeCaptureFile (LazyByteString.toStrict (encode value)) @?= Left (NonCanonicalCapture 1)
        , refusesEdit "an extra member at its first byte" "  \"run\":" "  \"extra\": 1,\n  \"run\":" (NonCanonicalCapture . offsetOf "run\":")
        , refusesEdit
            "a repeated key at the first byte where it differs from the next key"
            "  \"format-number\": 1,"
            "  \"format\": \"infector-capture\",\n  \"format-number\": 1,"
            (NonCanonicalCapture . (+ 6) . offsetOf "format-number")
        , refusesEdit
            "members in another order at the first moved byte"
            "  \"format-number\": 1,\n  \"run\": \"0123456789abcdef\","
            "  \"run\": \"0123456789abcdef\",\n  \"format-number\": 1,"
            (NonCanonicalCapture . offsetOf "format-number")
        , refusesEdit
            "removed fingerprints out of their order at the first one"
            "    \"1f2e3d4c5b6a7980\",\n    \"a1b2c3d4e5f60718\""
            "    \"a1b2c3d4e5f60718\",\n    \"1f2e3d4c5b6a7980\""
            (NonCanonicalCapture . offsetOf "1f2e3d4c5b6a7980")
        , refusesEdit "a line feed after the final line feed at the length of the writer's image" "\n}\n" "\n}\n\n" (NonCanonicalCapture . ByteString.length)
        , refusesEdit "the bytes without their final line feed at their own length" "\n}\n" "\n}" (NonCanonicalCapture . subtract 1 . ByteString.length)
        , refusesEdit
            "a repeated removed fingerprint at the byte where the next one starts"
            "    \"1f2e3d4c5b6a7980\","
            "    \"1f2e3d4c5b6a7980\",\n    \"1f2e3d4c5b6a7980\","
            (NonCanonicalCapture . offsetOf "a1b2c3d4e5f60718")
        ]
  where
    setMember :: Text
    setMember =
        Text.intercalate
            "\n"
            [ "  \"set\": {"
            , "    \"HASKELL_DIST_DIR\": \"dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0/t/layout-test\","
            , "    \"layout_datadir\": \"/work/layout/.\""
            , "  },"
            ]

    pathMember :: Text
    pathMember =
        Text.intercalate
            "\n"
            [ "    \"PATH\": ["
            , "      {"
            , "        \"kind\": \"added\","
            , "        \"segment\": \"/work/layout/dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0/x/layout-tool/build/layout-tool\""
            , "      },"
            , "      {"
            , "        \"kind\": \"inherited-value\""
            , "      }"
            , "    ],"
            ]

{- | Expects the golden file with one edit to fail this way.
The edit replaces the one occurrence of a text, and the failure may depend on the golden's bytes, such as the offset of a byte.
-}
refusesEdit :: String -> Text -> Text -> (ByteString -> CaptureFileFailure) -> TestTree
refusesEdit description original replacement failure =
    testCase ("refuses " <> description) $ do
        golden <- readToolFixture "capture-files/example.json"
        let text = decodeUtf8 golden
        when (Text.count original text /= 1) (assertFailure ("expected one occurrence of the edited text in the golden file: " <> show original))
        decodeCaptureFile (encodeUtf8 (Text.replace original replacement text)) @?= Left (failure golden)

-- | Characters that no key, path, or offset of the example capture holds, so a failure's 'show' holds one only when it quotes the file.
secretCharacters :: String
secretCharacters = "~^|"

-- | The offset of the first occurrence of a text in the golden's bytes.
offsetOf :: ByteString -> ByteString -> Int
offsetOf needle bytes = ByteString.length (fst (ByteString.breakSubstring needle bytes))

-- | The needles that occur in the bytes, in the order of their first occurrence.
orderOfAppearance :: [ByteString] -> ByteString -> [ByteString]
orderOfAppearance needles bytes = map snd (sortOn fst [(ByteString.length before, needle) | needle <- needles, let (before, after) = ByteString.breakSubstring needle bytes, not (ByteString.null after)])

-- | The digest of 16 literal hexadecimal digits.
digest :: Text -> IO Digest
digest digits = either (\rejection -> assertFailure ("expected a digest, but got " <> show rejection)) pure (parseDigest digits)
