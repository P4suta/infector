{-# LANGUAGE OverloadedStrings #-}

-- | The session file: absolute paths, the golden file, the decoder's failures, the constructor's rejections, the encoder, and the membership query.
module SessionTests (sessionTests, goldenSessionBytes) where

import ContractFiles (readContractFile)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, Property, PropertyT, evalEither, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.Digest (
    DigestRejection (EmptyDigest, NonHexadecimalCharacter, UppercaseDigit, WrongDigestLength),
    parseDigest,
    renderDigest,
 )
import Infector.Protocol.Path (relativeSourcePath, renderSourcePath)
import Infector.Protocol.Session (
    AbsolutePath,
    Session,
    SessionDecodeFailure (
        CarriageReturnInLine,
        DuplicateEntry,
        EmptySessionFile,
        InvalidUtf8,
        MissingFinalLineFeed,
        MissingRoot,
        MutableFileWithoutSourcePath,
        RelativePath,
        UnsortedEntry,
        WrongHeader
    ),
    SessionRejection (FileWithoutSourcePath, UnrepresentablePath),
    decodeSession,
    encodeSession,
    mutableSourcePath,
    parseAbsolutePath,
    parseSessionDigest,
    renderAbsolutePath,
    renderSessionDigest,
    session,
    sessionDigest,
    sessionFileName,
    sessionMutableFiles,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

sessionTests :: TestTree
sessionTests =
    testGroup
        "session file"
        [ absolutePathTests
        , goldenSessionTests
        , decoderTests
        , constructorTests
        , lookupTests
        , encoderTests
        , propertyTests
        , sessionDigestTests
        ]

-- | The parser of a session digest, which is to agree with the parser of a digest on every text.
sessionDigestTests :: TestTree
sessionDigestTests =
    testGroup
        "parseSessionDigest"
        ( [ testCase "reads 800ecb77ff2d1b1b as the digest of the golden file" $ do
                bytes <- goldenSessionBytes
                parseSessionDigest "800ecb77ff2d1b1b" @?= Right (sessionDigest bytes)
          , testProperty "reads the rendering of the digest of any bytes as that digest" renderedDigestReadsBack
          , testProperty "gives the rejection of parseDigest for every text that parseDigest refuses, and reads every other text as parseDigest does" agreesWithParseDigest
          ]
            <> [ refuses "" EmptyDigest
               , refuses "800ecb77ff2d1b1" (WrongDigestLength 15)
               , refuses "800ecb77ff2d1b1b0" (WrongDigestLength 17)
               , refuses "800ECB77ff2d1b1b" (UppercaseDigit 3 'E')
               , refuses "800ecb77ff2d1b1g" (NonHexadecimalCharacter 15 'g')
               , refuses "800ecb77 f2d1b1b" (NonHexadecimalCharacter 8 ' ')
               ]
        )
  where
    refuses :: Text -> DigestRejection -> TestTree
    refuses text reason =
        testCase ("refuses " <> show text <> " as " <> show reason) $
            parseSessionDigest text @?= Left reason

renderedDigestReadsBack :: Property
renderedDigestReadsBack = property $ do
    digest <- sessionDigest <$> forAll (Gen.bytes (Range.linear 0 64))
    parseSessionDigest (renderSessionDigest digest) === Right digest

agreesWithParseDigest :: Property
agreesWithParseDigest = property $ do
    text <- forAll (Gen.choice [Gen.text (Range.singleton 16) (Gen.element hexDigits), nearHexDigits])
    (renderSessionDigest <$> parseSessionDigest text) === (renderDigest <$> parseDigest text)
  where
    hexDigits :: [Char]
    hexDigits = ['0' .. '9'] <> ['a' .. 'f']

    nearHexDigits :: Gen Text
    nearHexDigits =
        Gen.text
            (Range.linear 0 20)
            (Gen.frequency [(12, Gen.element hexDigits), (1, Gen.element (['A' .. 'G'] <> ['g', ' ', 'é'])), (1, Gen.unicode)])

lookupTests :: TestTree
lookupTests =
    testGroup
        "mutableSourcePath"
        [ testCase "gives a mutable file below the root its path from the root" $ do
            built <- layoutSession
            lookUp built "/work/layout/src/Layout.hs" >>= (@?= Just "src/Layout.hs")
        , testCase "gives a mutable file outside the root a path that climbs with .." $ do
            built <- layoutSession
            lookUp built "/work/other/src/Foo.hs" >>= (@?= Just "../other/src/Foo.hs")
        , testCase "gives no path for the root or a file outside the mutable set, while a mutable file gets one" $ do
            built <- layoutSession
            lookUp built "/work/layout/src/Layout.hs" >>= (@?= Just "src/Layout.hs")
            lookUp built "/work/layout/src/Other.hs" >>= (@?= Nothing)
            lookUp built "/work/layout" >>= (@?= Nothing)
        , testProperty "gives every mutable file the path that relativeSourcePath gives from the root" agreesWithRelativeSourcePath
        ]
  where
    layoutSession :: IO Session
    layoutSession = do
        root <- absolute "/work/layout"
        files <- traverse absolute ["/work/layout/src/Layout.hs", "/work/other/src/Foo.hs"]
        valid (session root (Set.fromList files))

    lookUp :: Session -> Text -> IO (Maybe Text)
    lookUp built path = fmap renderSourcePath . mutableSourcePath built <$> absolute path

agreesWithRelativeSourcePath :: Property
agreesWithRelativeSourcePath = property $ do
    rootText <- forAll genAbsolutePath
    fileTexts <- forAll (Gen.list (Range.linear 1 12) genAbsolutePath)
    root <- buildAbsolute rootText
    files <- buildMutableFiles root fileTexts
    built <- evalEither (session root files)
    for_ files $ \file -> mutableSourcePath built file === relativeSourcePath root file

propertyTests :: TestTree
propertyTests =
    testGroup
        "properties"
        [ testProperty "decodes the encoding of every session without unrepresentable paths as that session" decodesEncoding
        , testProperty "gives a path a source path exactly when the list of mutable files holds it" membershipAgrees
        ]

decodesEncoding :: Property
decodesEncoding = property $ do
    rootText <- forAll genAbsolutePath
    fileTexts <- forAll (Gen.list (Range.linear 0 12) genAbsolutePath)
    root <- buildAbsolute rootText
    files <- buildMutableFiles root fileTexts
    built <- evalEither (session root files)
    decodeSession (encodeSession built) === Right built

membershipAgrees :: Property
membershipAgrees = property $ do
    rootText <- forAll genAbsolutePath
    fileTexts <- forAll (Gen.list (Range.linear 0 12) genAbsolutePath)
    queryText <- forAll (Gen.choice (genAbsolutePath : [Gen.element fileTexts | not (null fileTexts)]))
    root <- buildAbsolute rootText
    files <- buildMutableFiles root fileTexts
    query <- buildAbsolute queryText
    built <- evalEither (session root files)
    isJust (mutableSourcePath built query) === Set.member query files

{- | An absolute path whose segments hold any characters except @/@, a backslash, a line feed, and a carriage return.
A source path leads from such a root to every such file except the root itself.
-}
genAbsolutePath :: Gen Text
genAbsolutePath = ("/" <>) . Text.intercalate "/" <$> Gen.list (Range.linear 0 4) segment
  where
    segment :: Gen Text
    segment = Gen.text (Range.linear 1 8) (Gen.filter (`notElem` ['/', '\\', '\n', '\r']) (Gen.frequency [(8, Gen.alphaNum), (1, Gen.element ['.', '-', ' ', 'É']), (1, Gen.unicode)]))

-- | The generated mutable files without the root, so that each has a source path from the root.
buildMutableFiles :: AbsolutePath -> [Text] -> PropertyT IO (Set AbsolutePath)
buildMutableFiles root fileTexts = Set.delete root . Set.fromList <$> traverse buildAbsolute fileTexts

buildAbsolute :: Text -> PropertyT IO AbsolutePath
buildAbsolute = evalMaybe . parseAbsolutePath

decoderTests :: TestTree
decoderTests =
    testGroup
        "decodeSession"
        [ testCase "decodes a file without mutable files" $ do
            root <- absolute "/work/layout"
            expected <- valid (session root Set.empty)
            decodeSession "infector-session 1\n/work/layout\n" @?= Right expected
        , refuses "an empty file" "" EmptySessionFile
        , refuses "bytes that are not UTF-8" "infector-session 1\n/work/\xFF\n" InvalidUtf8
        , refuses "a last line without a line feed" "infector-session 1\n/work/layout" MissingFinalLineFeed
        , refuses "another format number" "infector-session 2\n/work/layout\n" WrongHeader
        , refuses "a header with a trailing space" "infector-session 1 \n/work/layout\n" WrongHeader
        , refuses "a header without a root" "infector-session 1\n" MissingRoot
        , refuses "a relative root" "infector-session 1\nwork/layout\n" (RelativePath 2)
        , refuses "a relative mutable file" "infector-session 1\n/work/layout\nsrc/Layout.hs\n" (RelativePath 3)
        , refuses "a carriage return in the root" "infector-session 1\n/work/lay\rout\n" (CarriageReturnInLine 2)
        , refuses "a mutable file followed by a carriage return" "infector-session 1\n/work/layout\n/work/layout/src/Layout.hs\r\n" (CarriageReturnInLine 3)
        , refuses
            "mutable files out of byte order"
            "infector-session 1\n/work/layout\n/work/layout/src/b.hs\n/work/layout/src/a.hs\n"
            (UnsortedEntry 4)
        , refuses
            "a directory listed before a file that shares its name, which byte order puts after it"
            "infector-session 1\n/work/layout\n/work/layout/src/Layout/Grid.hs\n/work/layout/src/Layout.hs\n"
            (UnsortedEntry 4)
        , refuses
            "a repeated mutable file"
            "infector-session 1\n/work/layout\n/work/layout/src/a.hs\n/work/layout/src/a.hs\n"
            (DuplicateEntry 4)
        , refuses
            "the root listed as a mutable file"
            "infector-session 1\n/work/layout\n/work/layout\n/work/layout/src/Layout.hs\n"
            (MutableFileWithoutSourcePath 3)
        , refuses
            "a mutable file whose path from the root holds a backslash"
            "infector-session 1\n/work/layout\n/work/layout/src/A.hs\n/work/layout/src/Odd\\Name.hs\n"
            (MutableFileWithoutSourcePath 4)
        ]
  where
    refuses :: String -> ByteString -> SessionDecodeFailure -> TestTree
    refuses description bytes failure =
        testCase ("refuses " <> description <> " as " <> show failure) $
            decodeSession bytes @?= Left failure

encoderTests :: TestTree
encoderTests =
    testGroup
        "encodeSession"
        [ testCase "encodes a session without mutable files as the header and the root" $ do
            root <- absolute "/work/layout"
            built <- valid (session root Set.empty)
            encodeSession built @?= "infector-session 1\n/work/layout\n"
        ]

constructorTests :: TestTree
constructorTests =
    testGroup
        "session"
        [ testCase "refuses a root that contains a line feed" $ do
            root <- absolute "/work/lay\nout"
            session root Set.empty @?= Left (UnrepresentablePath root)
        , testCase "refuses a mutable file that contains a carriage return" $ do
            root <- absolute "/work/layout"
            file <- absolute "/work/layout/src/Lay\rout.hs"
            session root (Set.singleton file) @?= Left (UnrepresentablePath file)
        , testCase "refuses the root among the mutable files as a file without a source path" $ do
            root <- absolute "/work/layout"
            file <- absolute "/work/layout/src/Layout.hs"
            session root (Set.fromList [root, file]) @?= Left (FileWithoutSourcePath root)
        , testCase "refuses a mutable file whose path from the root holds a backslash, but not one whose backslash lies in the root" $ do
            sharedRoot <- absolute "/work/la\\yout"
            sharedFile <- absolute "/work/la\\yout/src/Layout.hs"
            sessionMutableFiles <$> session sharedRoot (Set.singleton sharedFile) @?= Right (Set.singleton sharedFile)
            root <- absolute "/work/layout"
            file <- absolute "/work/layout/src/Odd\\Name.hs"
            session root (Set.singleton file) @?= Left (FileWithoutSourcePath file)
        , testCase "checks the root before the files, also when the root holds a line feed and is among the files" $ do
            root <- absolute "/work/lay\nout"
            file <- absolute "/work/lay\nout/src/Odd\\Name.hs"
            session root (Set.fromList [root, file]) @?= Left (UnrepresentablePath root)
        , testCase "names a file that holds a line break and has no source path as unrepresentable" $ do
            root <- absolute "/work/layout"
            file <- absolute "/work/layout/src/Odd\\Na\rme.hs"
            session root (Set.singleton file) @?= Left (UnrepresentablePath file)
        , testCase "names the first offending file in ascending order, whatever its defect" $ do
            root <- absolute "/work/layout"
            earlierBackslash <- absolute "/work/layout/a\\b.hs"
            laterLineFeed <- absolute "/work/layout/z\n.hs"
            session root (Set.fromList [laterLineFeed, earlierBackslash]) @?= Left (FileWithoutSourcePath earlierBackslash)
            earlierLineFeed <- absolute "/work/layout/a\n.hs"
            laterBackslash <- absolute "/work/layout/z\\b.hs"
            session root (Set.fromList [laterBackslash, earlierLineFeed]) @?= Left (UnrepresentablePath earlierLineFeed)
        ]

absolutePathTests :: TestTree
absolutePathTests =
    testGroup
        "parseAbsolutePath"
        [ testCase "accepts a path that starts with / and renders it unchanged" $
            (renderAbsolutePath <$> parseAbsolutePath "/work/layout") @?= Just "/work/layout"
        , testCase "accepts the root directory" $
            (renderAbsolutePath <$> parseAbsolutePath "/") @?= Just "/"
        , testCase "rejects a relative path" $
            parseAbsolutePath "work/layout" @?= Nothing
        , testCase "rejects the empty text" $
            parseAbsolutePath "" @?= Nothing
        ]

goldenSessionTests :: TestTree
goldenSessionTests =
    testGroup
        "golden session file"
        [ testCase "decodes fixtures/contract/session.txt into the root and the seven mutable files" $ do
            bytes <- goldenSessionBytes
            expected <- goldenSession
            decodeSession bytes @?= Right expected
        , testCase "encodes the golden session as the bytes of fixtures/contract/session.txt" $ do
            bytes <- goldenSessionBytes
            golden <- goldenSession
            encodeSession golden @?= bytes
        , testCase "gives the golden file the digest that md5 computed" $ do
            bytes <- goldenSessionBytes
            renderSessionDigest (sessionDigest bytes) @?= "800ecb77ff2d1b1b"
        , testCase "names the golden file after its digest" $ do
            bytes <- goldenSessionBytes
            sessionFileName (sessionDigest bytes) @?= "session-800ecb77ff2d1b1b.txt"
        ]

-- | The bytes of the golden session file, whose MD5 digest the system @md5@ tool printed as @800ecb77ff2d1b1bdcb01be7c405b369@.
goldenSessionBytes :: IO ByteString
goldenSessionBytes = readContractFile "session.txt"

-- | The session that the golden file holds, with its mutable files listed out of byte order.
goldenSession :: IO Session
goldenSession = do
    root <- absolute "/work/layout"
    files <-
        traverse
            absolute
            [ "/work/layout/src/ZipList.hs"
            , "/work/layout/src/Layout/Ébauche.hs"
            , "/work/layout/src/Layout/Grid.hs"
            , "/work/layout/src/Layout.hs"
            , "/work/layout/src/Layout/Zeta.hs"
            , "/work/layout/app/main.hs"
            , "/work/layout/src-extra/Extra.hs"
            ]
    valid (session root (Set.fromList files))

absolute :: Text -> IO AbsolutePath
absolute path = maybe (assertFailure ("a session fixture holds a path that is not absolute: " <> show path)) pure (parseAbsolutePath path)

-- | The session that the constructor builds, which fails the test when the constructor rejects a fixture.
valid :: Either SessionRejection Session -> IO Session
valid = either (\rejection -> assertFailure ("the constructor rejects a session fixture: " <> show rejection)) pure
