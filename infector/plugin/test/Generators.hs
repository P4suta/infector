{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Generators of raw field values that the validating constructors accept, and the steps that build typed values from them inside a property.
A property generates raw values and builds typed values afterwards, so a rejecting constructor fails the property instead of discarding its cases.
-}
module Generators (
    genText,
    genSourcePath,
    genKebabCase,
    genVariant,
    genSpanBounds,
    RawKey (..),
    genRawKey,
    KeyField (..),
    changeField,
    buildSourcePath,
    buildSpan,
    buildOperator,
    buildRawKey,
) where

import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, PropertyT, evalEither)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.MutantIdentity (
    MutantKey (MutantKey),
    OperatorId,
    SourcePath,
    SourceSpan,
    parseOperatorId,
    parseSourcePath,
    sourceSpan,
 )

-- | Text of any Unicode scalar values, biased toward characters that encoders must escape or count with care.
genText :: Gen Text
genText = Gen.text (Range.linear 0 12) character
  where
    character :: Gen Char
    character =
        Gen.frequency
            [ (6, Gen.alphaNum)
            , (2, Gen.element ['\x22', '\\', '/', ':', ',', ' ', '\t', '\n', '\r', '\b', '\f', '\NUL', '\ESC', '\US', '\DEL'])
            , (2, Gen.unicode)
            ]

-- | A relative path with @/@ separators whose last segment ends in @.hs@.
genSourcePath :: Gen Text
genSourcePath = do
    directories <- Gen.list (Range.linear 0 3) segment
    file <- segment
    pure (Text.intercalate "/" (directories <> [file <> ".hs"]))
  where
    segment :: Gen Text
    segment = Gen.text (Range.linear 1 8) (Gen.frequency [(9, Gen.alphaNum), (1, Gen.element ['_', '-', 'é', 'Ü'])])

-- | Segments of lowercase ASCII letters and digits joined by single hyphens.
genKebabCase :: Gen Text
genKebabCase = Text.intercalate "-" <$> Gen.list (Range.linear 1 3) (Gen.text (Range.linear 1 8) (Gen.element (['a' .. 'z'] <> ['0' .. '9'])))

genVariant :: Gen Text
genVariant = Gen.choice [pure "", genKebabCase, genText]

-- | The start line, start column, end line, and end column of a valid span, which may lie within one line, cover several lines, or be empty.
genSpanBounds :: Gen (Int, Int, Int, Int)
genSpanBounds = do
    startLine <- Gen.int (Range.linear 1 500)
    startColumn <- Gen.int (Range.linear 1 120)
    Gen.choice
        [ (startLine,startColumn,startLine,) <$> Gen.int (Range.linear startColumn 160)
        , (\extraLines endColumn -> (startLine, startColumn, startLine + extraLines, endColumn)) <$> Gen.int (Range.linear 1 20) <*> Gen.int (Range.linear 1 160)
        ]

-- | The raw values of the nine key fields.
type RawKey :: Type
data RawKey = RawKey
    { rawPath :: Text
    , rawStartLine :: Int
    , rawStartColumn :: Int
    , rawEndLine :: Int
    , rawEndColumn :: Int
    , rawOperator :: Text
    , rawVariant :: Text
    , rawOriginal :: Text
    , rawReplacement :: Text
    }
    deriving stock (Eq, Show)

{- | A raw key whose span starts on one of the first 100 lines and ends on one of the next 100.
Within those ranges, changing any one position keeps the span valid.
-}
genRawKey :: Gen RawKey
genRawKey =
    RawKey
        <$> genSourcePath
        <*> startLines
        <*> columns
        <*> endLines
        <*> columns
        <*> genKebabCase
        <*> genVariant
        <*> genText
        <*> genText

startLines :: Gen Int
startLines = Gen.int (Range.constant 1 100)

endLines :: Gen Int
endLines = Gen.int (Range.constant 101 200)

columns :: Gen Int
columns = Gen.int (Range.constant 1 200)

-- | One of the nine key fields.
type KeyField :: Type
data KeyField
    = PathField
    | StartLineField
    | StartColumnField
    | EndLineField
    | EndColumnField
    | OperatorField
    | VariantField
    | OriginalField
    | ReplacementField
    deriving stock (Bounded, Enum, Eq, Show)

-- | The raw key with a different valid value in one field and every other field unchanged.
changeField :: KeyField -> RawKey -> Gen RawKey
changeField field raw = case field of
    PathField -> (\new -> raw{rawPath = new}) <$> different (rawPath raw) genSourcePath
    StartLineField -> (\new -> raw{rawStartLine = new}) <$> different (rawStartLine raw) startLines
    StartColumnField -> (\new -> raw{rawStartColumn = new}) <$> different (rawStartColumn raw) columns
    EndLineField -> (\new -> raw{rawEndLine = new}) <$> different (rawEndLine raw) endLines
    EndColumnField -> (\new -> raw{rawEndColumn = new}) <$> different (rawEndColumn raw) columns
    OperatorField -> (\new -> raw{rawOperator = new}) <$> different (rawOperator raw) genKebabCase
    VariantField -> (\new -> raw{rawVariant = new}) <$> different (rawVariant raw) genVariant
    OriginalField -> (\new -> raw{rawOriginal = new}) <$> different (rawOriginal raw) genText
    ReplacementField -> (\new -> raw{rawReplacement = new}) <$> different (rawReplacement raw) genText
  where
    different :: (Eq a) => a -> Gen a -> Gen a
    different old = Gen.filter (/= old)

buildSourcePath :: Text -> PropertyT IO SourcePath
buildSourcePath = evalEither . parseSourcePath

buildSpan :: (Int, Int, Int, Int) -> PropertyT IO SourceSpan
buildSpan (startLine, startColumn, endLine, endColumn) = evalEither (sourceSpan startLine startColumn endLine endColumn)

buildOperator :: Text -> PropertyT IO OperatorId
buildOperator = evalEither . parseOperatorId

buildRawKey :: RawKey -> PropertyT IO MutantKey
buildRawKey raw =
    MutantKey
        <$> buildSourcePath (rawPath raw)
        <*> buildSpan (rawStartLine raw, rawStartColumn raw, rawEndLine raw, rawEndColumn raw)
        <*> buildOperator (rawOperator raw)
        <*> pure (rawVariant raw)
        <*> pure (rawOriginal raw)
        <*> pure (rawReplacement raw)
