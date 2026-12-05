{-# LANGUAGE OverloadedStrings #-}

{- | The pure protocol between the parent and the wrapper: the salt, the run id, the fingerprints, the segments, the snapshot, the inherited list, and cabal's environment.
Every environment here is synthetic, and no test reads the environment of the process.
-}
module CaptureProtocolTests (captureProtocolTests) where

import Data.ByteString qualified as ByteString
import Data.Char (toUpper)
import Data.Foldable (toList)
import Data.List (intercalate, nub, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Hedgehog (Gen, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CaptureProtocol (
    CabalEnvironmentFailure (SnapshotWithoutVariables),
    InheritedList,
    InheritedRejection (MalformedInheritedList),
    NameFingerprint (NameFingerprint),
    RunId (RunId),
    Salt,
    SaltRejection (MalformedSalt),
    SegmentFingerprint (SegmentFingerprint),
    cabalEnvironment,
    inheritedListOf,
    inheritedOf,
    inheritedRecords,
    inheritedRun,
    inheritedSeparator,
    joinSegments,
    nameFingerprint,
    parseInherited,
    parseSalt,
    renderInherited,
    renderSalt,
    runIdOf,
    saltFromBytes,
    segmentFingerprint,
    snapshotOf,
    snapshotVariables,
    splitSegments,
 )
import Infector.Protocol.Digest (Digest, digestOf, parseDigest, renderDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

captureProtocolTests :: TestTree
captureProtocolTests =
    testGroup
        "capture protocol"
        [ saltTests
        , testGroup
            "run id"
            [ testCase "derives one run id from one salt, and different run ids from different salts" $ do
                first <- saltOf [1 .. 16]
                again <- saltOf [1 .. 16]
                other <- saltOf [2 .. 17]
                (runIdOf first == runIdOf again, runIdOf first == runIdOf other) @?= (True, False)
            , testCase "derives the run id in a role of its own, so it equals no fingerprint of the empty strings under the same salt" $ do
                salt <- saltOf [1 .. 16]
                let RunId run = runIdOf salt
                    NameFingerprint name = nameFingerprint salt ""
                    SegmentFingerprint segment = segmentFingerprint salt "" ""
                distinct [run, name, segment]
            ]
        , fingerprintTests
        , testGroup
            "segments"
            [ testCase "splits a value at the separator, keeping empty segments, and the empty value into one empty segment" $
                [(value, toList (splitSegments ':' value)) | value <- map fst splits] @?= splits
            , testCase "splits only at the separator that it gets" $
                toList (splitSegments ';' "/a:/b;/c") @?= ["/a:/b", "/c"]
            , testProperty "joins the segments of a value back into the value, and splits joined segments back into the segments" $ property $ do
                separator <- forAll (Gen.element (":;" :: String))
                value <- forAll (Gen.string (Range.linear 0 12) (Gen.element ['a', 'b', ':', ';']))
                segments <- forAll (Gen.nonEmpty (Range.linear 1 5) (Gen.string (Range.linear 0 3) (Gen.element ['a', 'b'])))
                (joinSegments separator (splitSegments separator value), toList (splitSegments separator (joinSegments separator segments)))
                    === (value, toList segments)
            ]
        , testGroup
            "snapshot"
            [ snapshots "drops every name that starts with INFECTOR_" [("PATH", "/bin"), ("INFECTOR_CAPTURE_DIR", "/work/captures"), ("INFECTOR_", "1")] [("PATH", "/bin")]
            , snapshots
                "keeps names that only resemble the prefix, beside a name with the prefix"
                [("INFECTOR", "1"), ("infector_run", "2"), ("XINFECTOR_RUN", "3"), ("INFECTOR_RUN", "4")]
                [("INFECTOR", "1"), ("XINFECTOR_RUN", "3"), ("infector_run", "2")]
            , snapshots "keeps the first entry of a repeated name" [("HOME", "/work/first"), ("PATH", "/bin"), ("HOME", "/work/second")] [("HOME", "/work/first"), ("PATH", "/bin")]
            , snapshots "keeps a variable with the empty value, beside a dropped name" [("EMPTY", ""), ("INFECTOR_ACTIVE", "")] [("EMPTY", "")]
            ]
        , inheritedListTests
        , testGroup
            "cabal's environment"
            [ testCase "adds the capture directory, the salt, and the inherited list to the snapshot" $ do
                salt <- saltOf [1 .. 16]
                let snapshot = snapshotOf [("PATH", "/bin:/usr/bin"), ("HOME", "/work/home")]
                Map.toList <$> cabalEnvironment ':' salt "/work/captures" snapshot
                    @?= Right
                        [ ("HOME", "/work/home")
                        , ("INFECTOR_CAPTURE_DIR", "/work/captures")
                        , ("INFECTOR_CAPTURE_INHERITED", maybe "no inherited list" renderInherited (inheritedOf ':' salt snapshot))
                        , ("INFECTOR_CAPTURE_SALT", renderSalt salt)
                        , ("PATH", "/bin:/usr/bin")
                        ]
            , testCase "gives the inherited list at the separator that it gets" $ do
                salt <- saltOf [1 .. 16]
                let snapshot = snapshotOf [("PATH", "/a:/b;/c")]
                Map.toList <$> cabalEnvironment ';' salt "/work/captures" snapshot
                    @?= Right
                        [ ("INFECTOR_CAPTURE_DIR", "/work/captures")
                        , ("INFECTOR_CAPTURE_INHERITED", maybe "no inherited list" renderInherited (inheritedOf ';' salt snapshot))
                        , ("INFECTOR_CAPTURE_SALT", renderSalt salt)
                        , ("PATH", "/a:/b;/c")
                        ]
            , testCase "refuses a snapshot without variables, also one whose only names start with INFECTOR_, since it has no inherited list" $ do
                salt <- saltOf [1 .. 16]
                [Map.toList <$> cabalEnvironment ':' salt "/work/captures" (snapshotOf entries) | entries <- [[], [("INFECTOR_ACTIVE", "1")]]]
                    @?= [Left SnapshotWithoutVariables, Left SnapshotWithoutVariables]
            ]
        ]
  where
    splits :: [(String, [String])]
    splits =
        [ ("", [""])
        , ("/a", ["/a"])
        , ("/a:/b", ["/a", "/b"])
        , (":/a", ["", "/a"])
        , ("/a:", ["/a", ""])
        , ("::", ["", "", ""])
        , ("/a::/b", ["/a", "", "/b"])
        ]

{- | The inherited list of a snapshot, its rendering as one environment string, and its strict parser.
The expected renderings sort the records by their text, which agrees with the order of the digests, since a digest renders as 16 hexadecimal digits of fixed width.
-}
inheritedListTests :: TestTree
inheritedListTests =
    testGroup
        "inherited list"
        [ testCase "has no inherited list for a snapshot without variables, and one for a snapshot with a variable" $ do
            salt <- saltOf [1 .. 16]
            [isJust (inheritedOf ':' salt (snapshotOf entries)) | entries <- [[], [("PATH", "/bin")]]] @?= [False, True]
        , testCase "builds a list of at least one record and nothing of none" $ do
            let one = Map.singleton (NameFingerprint (digestOf "name")) (SegmentFingerprint (digestOf "segment") :| [])
            [isJust (inheritedListOf (RunId (digestOf "run")) ':' records) | records <- [Map.empty, one]] @?= [False, True]
        , testCase "carries the run id and the separator that it gets" $ do
            let one = Map.singleton (NameFingerprint (digestOf "name")) (SegmentFingerprint (digestOf "segment") :| [])
            boundTo <$> inheritedListOf (RunId (digestOf "run")) ';' one @?= Just (RunId (digestOf "run"), ';')
        , testCase "carries the run id of the salt and the separator of a snapshot's list" $ do
            salt <- saltOf [1 .. 16]
            boundTo <$> inheritedOf ';' salt (snapshotOf [("PATH", "/a;/b")]) @?= Just (runIdOf salt, ';')
        , testCase "renders the run id, the separator, and one record per variable in the ascending order of the name fingerprints" $ do
            salt <- saltOf [1 .. 16]
            let variables :: [(String, String)]
                variables = [("PATH", "/a::/b"), ("HOME", "/work/home"), ("EMPTY", "")]
                record :: (String, String) -> (String, [String])
                record (name, value) = (hex (nameDigest salt name), [hex (segmentDigest salt name segment) | segment <- plainSplit ':' value])
                records :: [(String, [String])]
                records = sortOn fst (map record variables)
                RunId run = runIdOf salt
            renderInherited <$> inheritedOf ':' salt (snapshotOf variables)
                @?= Just ("1;" <> hex run <> ";58;" <> intercalate "," [name <> "=" <> intercalate "." segments | (name, segments) <- records])
        , testCase "renders the separator's code point in decimal without a leading zero" $ do
            salt <- saltOf [1 .. 16]
            let RunId run = runIdOf salt
                rendered separator = renderInherited <$> inheritedOf separator salt (snapshotOf [("PATH", "/a")])
                expected decimal = "1;" <> hex run <> ";" <> decimal <> ";" <> hex (nameDigest salt "PATH") <> "=" <> hex (segmentDigest salt "PATH" "/a")
            [rendered separator | separator <- ";\NUL\x2028\x10FFFF"] @?= map (Just . expected) ["59", "0", "8232", "1114111"]
        , testCase "reads a literal list with its run id, its separator, and its record" $ do
            run <- literalDigest run16
            name <- literalDigest low
            segment <- literalDigest high
            fmap (\list -> (boundTo list, inheritedEntries list)) (parseInherited (bound <> oneRecord))
                @?= Right ((RunId run, ':'), [(NameFingerprint name, SegmentFingerprint segment :| [])])
        , testCase "reads the highest Unicode code point as an inherited-list separator" $
            fmap inheritedSeparator (parseInherited ("1;" <> run16 <> ";1114111;" <> oneRecord)) @?= Right '\x10FFFF'
        , testCase "gives a variable with the empty value one segment fingerprint" $ do
            salt <- saltOf [1 .. 16]
            inheritedEntries <$> inheritedOf ':' salt (snapshotOf [("EMPTY", "")]) @?= Just [(nameFingerprint salt "EMPTY", segmentFingerprint salt "EMPTY" "" :| [])]
        , testProperty "reads every rendered list as that list, with its run id and its separator" $ property $ do
            run <- forAll (RunId <$> genDigest)
            separator <- forAll Gen.unicodeAll
            records <- forAll (Gen.map (Range.linear 1 5) ((,) . NameFingerprint <$> genDigest <*> Gen.nonEmpty (Range.linear 1 4) (SegmentFingerprint <$> genDigest)))
            list <- evalMaybe (inheritedListOf run separator records)
            fmap (\parsed -> (boundTo parsed, inheritedEntries parsed)) (parseInherited (renderInherited list)) === Right ((run, separator), Map.toList records)
        , testCase "refuses the empty string and every malformed one" $
            [(text, inheritedEntries <$> parseInherited text) | text <- malformed]
                @?= [(text, Left MalformedInheritedList) | text <- malformed]
        ]
  where
    malformed :: [String]
    malformed =
        [ ""
        , "1"
        , "2;"
        , " 1;"
        , "1;"
        , "1;" <> low <> "=" <> high
        , "1;" <> run16 <> ";"
        , "1;" <> run16 <> ";58"
        , "1;" <> run16 <> ";58;"
        , "1;;58;" <> oneRecord
        , "1;" <> drop 1 run16 <> ";58;" <> oneRecord
        , "1;" <> map toUpper run16 <> ";58;" <> oneRecord
        , "1;" <> run16 <> ";;" <> oneRecord
        , "1;" <> run16 <> ";058;" <> oneRecord
        , "1;" <> run16 <> ";+58;" <> oneRecord
        , "1;" <> run16 <> ";5a;" <> oneRecord
        , "1;" <> run16 <> ";1114112;" <> oneRecord
        , "1;" <> run16 <> ";18446744073709551674;" <> oneRecord
        , "1;" <> run16 <> ";58;58;" <> oneRecord
        , "2;" <> run16 <> ";58;" <> oneRecord
        , bound <> ","
        , bound <> low
        , bound <> low <> "="
        , bound <> low <> "=" <> high <> "."
        , bound <> low <> "=" <> high <> ","
        , bound <> low <> "=." <> high
        , bound <> map toUpper ('a' : drop 1 low) <> "=" <> high
        , bound <> drop 1 low <> "=" <> high
        , bound <> high <> "=" <> low <> "," <> low <> "=" <> high
        , bound <> low <> "=" <> high <> "," <> low <> "=" <> high
        , bound <> low <> "0=" <> high
        , bound <> low <> "=" <> map toUpper high
        , bound <> low <> "=" <> high <> "\n"
        , bound <> low <> "=" <> high <> " "
        ]

    -- The three fields before the records of a well-formed list.
    bound :: String
    bound = "1;" <> run16 <> ";58;"

    oneRecord :: String
    oneRecord = low <> "=" <> high

    run16 :: String
    run16 = "0123456789abcdef"

    low :: String
    low = "0000000000000001"

    high :: String
    high = "00000000000000ff"

    literalDigest :: String -> IO Digest
    literalDigest digits = either (\rejection -> assertFailure ("expected a digest, but got " <> show rejection)) pure (parseDigest (Text.pack digits))

    hex :: Digest -> String
    hex = Text.unpack . renderDigest

-- | The digest of generated bytes.
genDigest :: Gen Digest
genDigest = digestOf <$> Gen.bytes (Range.linear 0 8)

-- | The run id and the separator that an inherited list carries.
boundTo :: InheritedList -> (RunId, Char)
boundTo list = (inheritedRun list, inheritedSeparator list)

-- | The records of an inherited list in their order.
inheritedEntries :: InheritedList -> [(NameFingerprint, NonEmpty SegmentFingerprint)]
inheritedEntries = Map.toList . inheritedRecords

-- | The segments of a value at the separator, by the test's own splitting.
plainSplit :: Char -> String -> [String]
plainSplit separator value = case break (== separator) value of
    (segment, []) -> [segment]
    (segment, _ : rest) -> segment : plainSplit separator rest

nameDigest :: Salt -> String -> Digest
nameDigest salt name = let NameFingerprint digest = nameFingerprint salt name in digest

segmentDigest :: Salt -> String -> String -> Digest
segmentDigest salt name segment = let SegmentFingerprint digest = segmentFingerprint salt name segment in digest

{- | The fingerprints of names and segments, which depend on the salt, the role, and every character of their strings.
A conversion to `Text` would turn every lone surrogate into the replacement character `U+FFFD`, so the tests compare lone surrogates with each other and with that character.
-}
fingerprintTests :: TestTree
fingerprintTests =
    testGroup
        "fingerprints"
        [ testCase "depend on the salt" $ do
            first <- saltOf [1 .. 16]
            other <- saltOf [2 .. 17]
            distinct [nameDigest first "PATH", nameDigest other "PATH"]
            distinct [segmentDigest first "PATH" "/bin", segmentDigest other "PATH" "/bin"]
        , testCase "depend on the role, so a name and a segment of the same text differ" $ do
            salt <- saltOf [1 .. 16]
            distinct [nameDigest salt "PATH", segmentDigest salt "PATH" "", segmentDigest salt "" "PATH"]
        , testCase "depend on the name of a segment's variable" $ do
            salt <- saltOf [1 .. 16]
            distinct [segmentDigest salt "PATH" "/bin", segmentDigest salt "MANPATH" "/bin"]
        , testCase "depend on the segment" $ do
            salt <- saltOf [1 .. 16]
            distinct [segmentDigest salt "PATH" "/bin", segmentDigest salt "PATH" "/usr/bin", segmentDigest salt "PATH" ""]
        , testCase "keep the boundary between a name and its segment" $ do
            salt <- saltOf [1 .. 16]
            distinct [segmentDigest salt "ab" "c", segmentDigest salt "a" "bc"]
        , testCase "tell two lone surrogates apart, and a lone surrogate from U+FFFD" $ do
            salt <- saltOf [1 .. 16]
            distinct [nameDigest salt "a\xD800", nameDigest salt "a\xDC00", nameDigest salt "a\xFFFD"]
            distinct [segmentDigest salt "PATH" "a\xD800", segmentDigest salt "PATH" "a\xDC00", segmentDigest salt "PATH" "a\xFFFD"]
        , testCase "encode a code point past 16 bits in full, so U+10041 and A differ" $ do
            salt <- saltOf [1 .. 16]
            distinct [nameDigest salt "\x10041", nameDigest salt "A"]
        , testCase "encode a length past 8 bits in full, so 256 NUL characters in the name or in the segment differ" $ do
            salt <- saltOf [1 .. 16]
            distinct [segmentDigest salt (replicate 256 '\NUL') "", segmentDigest salt "" (replicate 256 '\NUL')]
        , testProperty "give equal name fingerprints exactly to equal names, lone surrogates included" $ property $ do
            salt <- evalMaybe . saltFromBytes =<< forAll (Gen.bytes (Range.singleton 16))
            first <- forAll genRawString
            other <- forAll genRawString
            (nameFingerprint salt first == nameFingerprint salt other) === (first == other)
        , testProperty "give equal segment fingerprints under one name exactly to equal segments, lone surrogates included" $ property $ do
            salt <- evalMaybe . saltFromBytes =<< forAll (Gen.bytes (Range.singleton 16))
            name <- forAll genRawString
            first <- forAll genRawString
            other <- forAll genRawString
            (segmentFingerprint salt name first == segmentFingerprint salt name other) === (first == other)
        ]

-- | Short strings of any characters, often lone surrogates and the replacement character, so two strings often differ in one of them alone.
genRawString :: Gen String
genRawString = Gen.string (Range.linear 0 4) (Gen.frequency [(3, Gen.element ("ab" :: String)), (2, Gen.element ("\xD800\xDBFF\xDC00\xDFFF\xFFFD" :: String)), (1, Gen.unicodeAll)])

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

-- | Expects the snapshot of these entries to hold exactly these variables.
snapshots :: String -> [(String, String)] -> [(String, String)] -> TestTree
snapshots description entries variables = testCase description (Map.toList (snapshotVariables (snapshotOf entries)) @?= variables)

-- | Expects the digests to differ from each other.
distinct :: [Digest] -> Assertion
distinct digests = length (nub digests) @?= length digests

-- | The salt of these bytes, which must be 16.
saltOf :: [Integer] -> IO Salt
saltOf bytes = maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack (map fromInteger bytes)))
