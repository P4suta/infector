{-# LANGUAGE OverloadedStrings #-}

-- | The 64-bit digest against the first 16 hexadecimal digits that the system @md5@ tool prints for the same bytes.
module DigestTests (digestTests) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Infector.Protocol.Digest (digestOf, renderDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

digestTests :: TestTree
digestTests =
    testGroup
        "digestOf"
        [ md5Case "the empty byte string" "" "d41d8cd98f00b204"
        , md5Case "abc" "abc" "900150983cd24fb0"
        , md5Case "the UTF-8 bytes of Größe" (encodeUtf8 "Größe") "d248453369cf82a6"
        , md5Case "168, whose digest starts with two zero digits" "168" "006f52e9102a8d3b"
        ]

md5Case :: String -> ByteString -> Text -> TestTree
md5Case description bytes expected =
    testCase ("renders the first 16 digits that md5 prints for " <> description) $
        renderDigest (digestOf bytes) @?= expected
