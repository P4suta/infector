{-# LANGUAGE OverloadedStrings #-}

-- | The session file: absolute paths, the golden file, the decoder's failures, the encoder's refusal, and the membership query.
module SessionTests (sessionTests, goldenSessionBytes) where

import ContractFiles (readContractFile)
import Data.ByteString (ByteString)
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Protocol.Session (
    AbsolutePath,
    Session (Session),
    SessionDecodeFailure (
        CarriageReturnInLine,
        DuplicateEntry,
        EmptySessionFile,
        InvalidUtf8,
        MissingFinalLineFeed,
        MissingRoot,
        RelativePath,
        UnsortedEntry,
        WrongHeader
    ),
    SessionRefusal (UnrepresentablePath),
    decodeSession,
    encodeSession,
    parseAbsolutePath,
    renderAbsolutePath,
    renderSessionDigest,
    sessionDigest,
    sessionFileName,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

sessionTests :: TestTree
sessionTests =
    testGroup
        "session file"
        [ absolutePathTests
        , goldenSessionTests
        , decoderTests
        , encoderTests
        ]

decoderTests :: TestTree
decoderTests =
    testGroup
        "decodeSession"
        [ testCase "decodes a file without mutable files" $ do
            root <- absolute "/work/layout"
            decodeSession "infector-session 1\n/work/layout\n" @?= Right (Session root Set.empty)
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
            encodeSession (Session root Set.empty) @?= Right "infector-session 1\n/work/layout\n"
        , testCase "refuses a root that contains a line feed" $ do
            root <- absolute "/work/lay\nout"
            encodeSession (Session root Set.empty) @?= Left (UnrepresentablePath root)
        , testCase "refuses a mutable file that contains a carriage return" $ do
            root <- absolute "/work/layout"
            file <- absolute "/work/layout/src/Lay\rout.hs"
            encodeSession (Session root (Set.singleton file)) @?= Left (UnrepresentablePath file)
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
            session <- goldenSession
            encodeSession session @?= Right bytes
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
goldenSession =
    Session
        <$> absolute "/work/layout"
        <*> ( Set.fromList
                <$> traverse
                    absolute
                    [ "/work/layout/src/ZipList.hs"
                    , "/work/layout/src/Layout/Ébauche.hs"
                    , "/work/layout/src/Layout/Grid.hs"
                    , "/work/layout/src/Layout.hs"
                    , "/work/layout/src/Layout/Zeta.hs"
                    , "/work/layout/app/main.hs"
                    , "/work/layout/src-extra/Extra.hs"
                    ]
            )

absolute :: Text -> IO AbsolutePath
absolute path = maybe (assertFailure ("a session fixture holds a path that is not absolute: " <> show path)) pure (parseAbsolutePath path)
