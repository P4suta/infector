{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The identity of a mutant: the key fields that locate and describe its patch, and the id derived from them.
The key holds the project-relative path instead of the unit and module, so a source file that two units compile yields the same ids in both.
-}
module Infector.Protocol.MutantIdentity (
    SourcePath,
    parseSourcePath,
    relativeSourcePath,
    renderSourcePath,
    SourcePathRejection (..),
    SourceSpan,
    sourceSpan,
    spanStartLine,
    spanStartColumn,
    spanEndLine,
    spanEndColumn,
    SpanRejection (..),
    OperatorId,
    parseOperatorId,
    renderOperatorId,
    OperatorIdRejection (..),
    MutantKey (..),
    mutantKeyFields,
    encodeNetstrings,
    MutantId,
    mutantIdOf,
    renderMutantId,
    parseMutantId,
) where

import Data.ByteString (ByteString)
import Data.Char (isAsciiLower, isDigit)
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Infector.Protocol.Digest (Digest, DigestRejection, digestOf, parseDigest, renderDigest)
import Infector.Protocol.Netstring (netstring)
import Infector.Protocol.Path (
    SourcePath,
    SourcePathRejection (AbsoluteSourcePath, BackslashInSourcePath, EmptySourcePath),
    parseSourcePath,
    relativeSourcePath,
    renderSourcePath,
 )

-- | A source span with 1-based lines and columns as GHC reports them, whose end column lies one past the last character.
type SourceSpan :: Type
data SourceSpan = SourceSpan Int Int Int Int
    deriving stock (Eq, Ord, Show)

-- | Why four numbers aren't a source span.
type SpanRejection :: Type
data SpanRejection
    = -- | A line or a column is below 1.
      PositionBelowOne
    | -- | The end position comes before the start position.
      EndBeforeStart
    deriving stock (Eq, Show)

{- | Accepts the start line, start column, end line, and end column of a span.
Every position must be at least 1, and the end must not come before the start, though it may equal it.
-}
sourceSpan :: Int -> Int -> Int -> Int -> Either SpanRejection SourceSpan
sourceSpan startLine startColumn endLine endColumn
    | any (< 1) [startLine, startColumn, endLine, endColumn] = Left PositionBelowOne
    | (endLine, endColumn) < (startLine, startColumn) = Left EndBeforeStart
    | otherwise = Right (SourceSpan startLine startColumn endLine endColumn)

-- | One-based line of the first character in the span.
spanStartLine :: SourceSpan -> Int
spanStartLine (SourceSpan startLine _ _ _) = startLine

-- | One-based column where the span begins.
spanStartColumn :: SourceSpan -> Int
spanStartColumn (SourceSpan _ startColumn _ _) = startColumn

-- | One-based line of the exclusive end position.
spanEndLine :: SourceSpan -> Int
spanEndLine (SourceSpan _ _ endLine _) = endLine

-- | One-based column of the exclusive end position.
spanEndColumn :: SourceSpan -> Int
spanEndColumn (SourceSpan _ _ _ endColumn) = endColumn

-- | The stable kebab-case id of a mutation operator, such as @arithmetic-operator@.
type OperatorId :: Type
newtype OperatorId = OperatorId Text
    deriving stock (Eq, Ord, Show)

-- | Why a text isn't an operator id.
type OperatorIdRejection :: Type
data OperatorIdRejection
    = EmptyOperatorId
    | -- | The text doesn't consist of segments of lowercase ASCII letters and digits joined by single hyphens.
      OperatorIdNotKebabCase
    deriving stock (Eq, Show)

-- | Accepts kebab-case: one or more segments of lowercase ASCII letters and digits, joined by single hyphens.
parseOperatorId :: Text -> Either OperatorIdRejection OperatorId
parseOperatorId operator
    | Text.null operator = Left EmptyOperatorId
    | all isSegment (Text.splitOn "-" operator) = Right (OperatorId operator)
    | otherwise = Left OperatorIdNotKebabCase
  where
    isSegment :: Text -> Bool
    isSegment segment = not (Text.null segment) && Text.all (\character -> isAsciiLower character || isDigit character) segment

-- | Return the operator name used in manifests and reports.
renderOperatorId :: OperatorId -> Text
renderOperatorId (OperatorId operator) = operator

-- | The fields that identify a mutant.
type MutantKey :: Type
data MutantKey = MutantKey
    { keyPath :: SourcePath
    , keySpan :: SourceSpan
    , keyOperator :: OperatorId
    , keyVariant :: Text
    -- ^ Distinguishes the replacements that one operator offers at one site, and may be empty.
    , keyOriginal :: Text
    -- ^ The source text at the span.
    , keyReplacement :: Text
    -- ^ The text that replaces the original text in the mutant's patch.
    }
    deriving stock (Eq, Show)

{- | The nine fields that a mutant's id encodes, in order.
The path, the start line, the start column, the end line, and the end column come first.
The operator id, the variant, the original text, and the replacement text follow.
Each number appears as its decimal digits.
-}
mutantKeyFields :: MutantKey -> [Text]
mutantKeyFields key =
    [renderSourcePath (keyPath key)]
        <> map (Text.pack . show) [spanStartLine site, spanStartColumn site, spanEndLine site, spanEndColumn site]
        <> [renderOperatorId (keyOperator key), keyVariant key, keyOriginal key, keyReplacement key]
  where
    site :: SourceSpan
    site = keySpan key

{- | The concatenation of one netstring per field.
A netstring is the decimal length in bytes of the field's UTF-8 encoding, a colon, those bytes, and a comma, so @abc@ becomes @3:abc,@.
No two different lists of fields have the same encoding.
-}
encodeNetstrings :: [Text] -> ByteString
encodeNetstrings = foldMap (netstring . encodeUtf8)

-- | A mutant's id: the digest of the netstring encoding of its key's fields.
type MutantId :: Type
newtype MutantId = MutantId Digest
    deriving stock (Eq, Ord, Show)

-- | Hash the netstring encoding of the key to identify the same edit across Cabal units.
mutantIdOf :: MutantKey -> MutantId
mutantIdOf key = MutantId (digestOf (encodeNetstrings (mutantKeyFields key)))

-- | The id as 16 lowercase hexadecimal digits.
renderMutantId :: MutantId -> Text
renderMutantId (MutantId digest) = renderDigest digest

-- | Reads an id from exactly 16 lowercase hexadecimal digits, the inverse of 'renderMutantId'.
parseMutantId :: Text -> Either DigestRejection MutantId
parseMutantId text = MutantId <$> parseDigest text
