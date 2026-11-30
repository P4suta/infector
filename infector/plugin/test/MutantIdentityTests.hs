{-# LANGUAGE OverloadedStrings #-}

-- | Mutant identity: the validated key fields, the netstring encoding of a key, and the id derived from it.
module MutantIdentityTests (mutantIdentityTests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import GoldenKeys (
    GoldenKey (goldenDescription, goldenId, goldenNetstrings),
    buildKey,
    goldenKeys,
    negatedCondition,
    plusToMinus,
 )
import Infector.Protocol.Digest (
    DigestRejection (EmptyDigest, NonHexadecimalCharacter, UppercaseDigit, WrongDigestLength),
 )
import Infector.Protocol.MutantIdentity (
    OperatorIdRejection (EmptyOperatorId, OperatorIdNotKebabCase),
    SourcePathRejection (AbsoluteSourcePath, BackslashInSourcePath, EmptySourcePath),
    SpanRejection (EndBeforeStart, PositionBelowOne),
    encodeNetstrings,
    mutantIdOf,
    mutantKeyFields,
    parseMutantId,
    parseOperatorId,
    parseSourcePath,
    renderMutantId,
    renderOperatorId,
    renderSourcePath,
    sourceSpan,
    spanEndColumn,
    spanEndLine,
    spanStartColumn,
    spanStartLine,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

mutantIdentityTests :: TestTree
mutantIdentityTests =
    testGroup
        "mutant identity"
        [ sourcePathTests
        , sourceSpanTests
        , operatorIdTests
        , keyFieldTests
        , netstringTests
        , goldenIdTests
        , parseMutantIdTests
        ]

parseMutantIdTests :: TestTree
parseMutantIdTests =
    testGroup
        "parseMutantId"
        ( [ roundTrips "b7a283aa95a37618"
          , roundTrips "006f52e9102a8d3b"
          , roundTrips "0000000000000000"
          , roundTrips "ffffffffffffffff"
          ]
            <> [ testCase ("reads the golden id of " <> goldenDescription golden <> " as the id of its key") $ do
                    key <- buildKey golden
                    parseMutantId (goldenId golden) @?= Right (mutantIdOf key)
               | golden <- goldenKeys
               ]
            <> [ rejects "" EmptyDigest
               , rejects "b7a283aa95a3761" (WrongDigestLength 15)
               , rejects "b7a283aa95a376180" (WrongDigestLength 17)
               , rejects "B7a283aa95a37618" (UppercaseDigit 0 'B')
               , rejects "b7a283aa95a3761F" (UppercaseDigit 15 'F')
               , rejects "b7a283aa95a3761G" (NonHexadecimalCharacter 15 'G')
               , rejects "b7a283aa95a3761g" (NonHexadecimalCharacter 15 'g')
               , rejects "b7a283aa 5a37618" (NonHexadecimalCharacter 8 ' ')
               , rejects "b7a283aa95a3761é" (NonHexadecimalCharacter 15 'é')
               ]
        )
  where
    roundTrips :: Text -> TestTree
    roundTrips text =
        testCase ("reads " <> quoted text <> " and renders it unchanged") $
            (renderMutantId <$> parseMutantId text) @?= Right text

    rejects :: Text -> DigestRejection -> TestTree
    rejects text reason =
        testCase ("rejects " <> quoted text <> " as " <> show reason) $
            parseMutantId text @?= Left reason

keyFieldTests :: TestTree
keyFieldTests =
    testGroup
        "mutantKeyFields"
        [ testCase "lists the path, the four positions in decimal, the operator, the variant, the original, and the replacement" $ do
            key <- buildKey plusToMinus
            mutantKeyFields key @?= ["src/Layout.hs", "6", "28", "6", "29", "arithmetic-operator", "plus-to-minus", "+", "-"]
        , testCase "keeps an empty variant as an empty field" $ do
            key <- buildKey negatedCondition
            mutantKeyFields key @?= ["app/main.hs", "12", "7", "12", "12", "condition-negation", "", "n > 0", "not (n > 0)"]
        ]

netstringTests :: TestTree
netstringTests =
    testGroup
        "encodeNetstrings"
        ( [ testCase "encodes no fields as no bytes" $
                encodeNetstrings [] @?= ""
          , testCase "encodes abc as 3:abc," $
                encodeNetstrings ["abc"] @?= "3:abc,"
          , testCase "counts the UTF-8 bytes of a field, not its characters" $
                encodeNetstrings ["", "é"] @?= "0:,2:\xC3\xA9,"
          , testCase "keeps colons and commas inside a field" $
                encodeNetstrings [",", ":"] @?= "1:,,1::,"
          ]
            <> [ testCase ("encodes the fields of " <> goldenDescription golden <> " as the netstrings written by hand") $ do
                    key <- buildKey golden
                    encodeNetstrings (mutantKeyFields key) @?= encodeUtf8 (goldenNetstrings golden)
               | golden <- goldenKeys
               ]
        )

goldenIdTests :: TestTree
goldenIdTests =
    testGroup
        "mutantIdOf"
        [ testCase ("gives " <> goldenDescription golden <> " the id that md5 computed") $ do
            key <- buildKey golden
            renderMutantId (mutantIdOf key) @?= goldenId golden
        | golden <- goldenKeys
        ]

sourcePathTests :: TestTree
sourcePathTests =
    testGroup
        "parseSourcePath"
        [ accepts "src/Layout.hs"
        , accepts "Main.hs"
        , accepts "src/Layout/Ébauche.hs"
        , rejects "" EmptySourcePath
        , rejects "/work/layout/src/Layout.hs" AbsoluteSourcePath
        , rejects "src\\Layout.hs" BackslashInSourcePath
        ]
  where
    accepts :: Text -> TestTree
    accepts path =
        testCase ("accepts " <> quoted path <> " and renders it unchanged") $
            (renderSourcePath <$> parseSourcePath path) @?= Right path

    rejects :: Text -> SourcePathRejection -> TestTree
    rejects path reason =
        testCase ("rejects " <> quoted path <> " as " <> show reason) $
            parseSourcePath path @?= Left reason

sourceSpanTests :: TestTree
sourceSpanTests =
    testGroup
        "sourceSpan"
        [ accepts "a span within one line" (6, 28, 6, 29)
        , accepts "a span over three lines whose end column lies left of its start column" (1, 10, 3, 1)
        , accepts "an empty span" (4, 7, 4, 7)
        , rejects "a start line of 0" (0, 1, 1, 1) PositionBelowOne
        , rejects "a start column of 0" (1, 0, 1, 1) PositionBelowOne
        , rejects "an end column of 0" (1, 1, 2, 0) PositionBelowOne
        , rejects "an end line before the start line" (5, 3, 4, 9) EndBeforeStart
        , rejects "an end column before the start column on the same line" (5, 9, 5, 8) EndBeforeStart
        ]
  where
    accepts :: String -> (Int, Int, Int, Int) -> TestTree
    accepts description positions@(startLine, startColumn, endLine, endColumn) =
        testCase ("accepts " <> description <> " and keeps its positions") $
            ((\accepted -> (spanStartLine accepted, spanStartColumn accepted, spanEndLine accepted, spanEndColumn accepted)) <$> sourceSpan startLine startColumn endLine endColumn)
                @?= Right positions

    rejects :: String -> (Int, Int, Int, Int) -> SpanRejection -> TestTree
    rejects description (startLine, startColumn, endLine, endColumn) reason =
        testCase ("rejects " <> description <> " as " <> show reason) $
            sourceSpan startLine startColumn endLine endColumn @?= Left reason

operatorIdTests :: TestTree
operatorIdTests =
    testGroup
        "parseOperatorId"
        [ accepts "arithmetic-operator"
        , accepts "parity"
        , accepts "comparison-boundary"
        , rejects "" EmptyOperatorId
        , rejects "Arithmetic-operator" OperatorIdNotKebabCase
        , rejects "arithmetic_operator" OperatorIdNotKebabCase
        , rejects "arithmetic operator" OperatorIdNotKebabCase
        , rejects "-arithmetic" OperatorIdNotKebabCase
        , rejects "arithmetic-" OperatorIdNotKebabCase
        , rejects "arithmetic--operator" OperatorIdNotKebabCase
        ]
  where
    accepts :: Text -> TestTree
    accepts operator =
        testCase ("accepts " <> quoted operator <> " and renders it unchanged") $
            (renderOperatorId <$> parseOperatorId operator) @?= Right operator

    rejects :: Text -> OperatorIdRejection -> TestTree
    rejects operator reason =
        testCase ("rejects " <> quoted operator <> " as " <> show reason) $
            parseOperatorId operator @?= Left reason

quoted :: Text -> String
quoted text = "\"" <> Text.unpack text <> "\""
