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
