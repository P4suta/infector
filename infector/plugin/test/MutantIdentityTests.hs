{-# LANGUAGE OverloadedStrings #-}

-- | Mutant identity: the validated key fields, the netstring encoding of a key, and the id derived from it.
module MutantIdentityTests (mutantIdentityTests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.MutantIdentity (
    OperatorIdRejection (EmptyOperatorId, OperatorIdNotKebabCase),
    SourcePathRejection (AbsoluteSourcePath, BackslashInSourcePath, EmptySourcePath),
    SpanRejection (EndBeforeStart, PositionBelowOne),
    parseOperatorId,
    parseSourcePath,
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
