{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The manifest that the plugin writes for each module whose canonical source path is in the session's mutable set, and its JSON encoding.
The plugin writes no manifest for any other module.
Every JSON key is kebab-case, and the documentation of each type names its keys in the order the encoder writes them.
-}
module Infector.Protocol.Manifest (
    Manifest (..),
    PluginIdentity (..),
    SourceFile (..),
    ModuleOutcome (..),
    Instrumentation (..),
    MutantRecord (..),
    RejectedCandidate (..),
    RejectionReason (..),
    renderRejectionReason,
    parseRejectionReason,
    SkippedRegion (..),
    SkipReason (..),
    renderSkipReason,
    parseSkipReason,
    encodeManifest,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.Char (ord)
import Data.Foldable (find, toList)
import Data.Kind (Type)
import Data.List (intersperse, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.Digest (Digest, renderDigest)
import Infector.Protocol.MutantIdentity (
    MutantKey (MutantKey, keyOperator, keyOriginal, keyPath, keyReplacement, keySpan, keyVariant),
    OperatorId,
    SourcePath,
    SourceSpan,
    mutantIdOf,
    renderMutantId,
    renderOperatorId,
    renderSourcePath,
    spanEndColumn,
    spanEndLine,
    spanStartColumn,
    spanStartLine,
 )
import Infector.Protocol.Session (SessionDigest, renderSessionDigest)

{- | One mutable module's manifest, encoded as an object with the keys @schema@, @plugin@, @session@, @unit@, @module@, @source@, and @status@, followed by the keys of its outcome.
The key @schema@ always holds the number 1.
A span is an object with the keys @start-line@, @start-column@, @end-line@, and @end-column@.
-}
type Manifest :: Type
data Manifest = Manifest
    { manifestPlugin :: PluginIdentity
    , manifestSession :: SessionDigest
    -- ^ The digest of the session file that the plugin read.
    , manifestUnit :: Text
    -- ^ The id of the unit that compiled the module.
    , manifestModule :: Text
    -- ^ The module name.
    , manifestSource :: SourceFile
    , manifestOutcome :: ModuleOutcome
    }
    deriving stock (Eq, Show)

-- | The plugin that wrote the manifest, encoded with the keys @version@ and @build@.
type PluginIdentity :: Type
data PluginIdentity = PluginIdentity
    { pluginVersion :: Text
    , pluginBuild :: Digest
    -- ^ The digest that the plugin computes from its own sources while it compiles, written as 16 lowercase hexadecimal digits.
    }
    deriving stock (Eq, Show)

-- | The module's source file, encoded with the keys @path@ and @hash@.
type SourceFile :: Type
data SourceFile = SourceFile
    { sourceFilePath :: SourcePath
    , sourceFileHash :: Digest
    {- ^ The digest of the source file's exact bytes, written as 16 lowercase hexadecimal digits.
    It equals the first eight bytes of the MD5 digest that GHC keeps for the module's source.
    -}
    }
    deriving stock (Eq, Show)

-- | What the plugin did with a mutable module.
type ModuleOutcome :: Type
data ModuleOutcome
    = -- | The key @status@ holds @instrumented@, and the keys @mutants@, @rejected@, and @skipped-regions@ follow.
      Instrumented Instrumentation
    | {- | The key @status@ holds @internal-error@, and the key @detail@ follows with the rendered exception.
      The module stayed unchanged, and no collection key appears.
      -}
      InternalError Text
    deriving stock (Eq, Show)

-- | The collections of an instrumented module.
type Instrumentation :: Type
data Instrumentation = Instrumentation
    { instrumentationMutants :: [MutantRecord]
    , instrumentationRejected :: [RejectedCandidate]
    , instrumentationSkippedRegions :: [SkippedRegion]
    }
    deriving stock (Eq, Show)

{- | An accepted mutant, encoded with the keys @id@, @operator@, @variant@, @span@, @original@, @replacement@, @declaration-path@, and @occurrences@.
Its id derives from the manifest's source path and the mutant's span, operator, variant, original text, and replacement text.
-}
type MutantRecord :: Type
data MutantRecord = MutantRecord
    { mutantOperator :: OperatorId
    , mutantVariant :: Text
    , mutantSpan :: SourceSpan
    , mutantOriginal :: Text
    , mutantReplacement :: Text
    , mutantDeclarationPath :: NonEmpty Text
    {- ^ The names of the declarations from the top-level binding, which comes first, down to the innermost one that encloses the mutant.
    The encoder writes it as an array of strings.
    -}
    , mutantOccurrences :: Int
    -- ^ How many places of the typechecked syntax tree carry the mutant's span.
    }
    deriving stock (Eq, Show)

{- | A candidate that the plugin rejected, encoded with the keys @operator@, @variant@, @span@, @original@, @replacement@, @reason@, and @detail@.
The key @replacement@ appears only when the candidate has a replacement.
-}
type RejectedCandidate :: Type
data RejectedCandidate = RejectedCandidate
    { candidateOperator :: OperatorId
    , candidateVariant :: Text
    , candidateSpan :: SourceSpan
    , candidateOriginal :: Text
    , candidateReplacement :: Maybe Text
    , candidateReason :: RejectionReason
    , candidateDetail :: Text
    -- ^ The diagnostic or explanation behind the reason, which may be empty.
    }
    deriving stock (Eq, Show)

-- | Why the plugin rejected a candidate, encoded as the code in each constructor's documentation.
type RejectionReason :: Type
data RejectionReason
    = -- | @replacement-not-in-scope@
      ReplacementNotInScope
    | -- | @replacement-shadowed@
      ReplacementShadowed
    | -- | @type-mismatch@
      TypeMismatch
    | -- | @core-lint@
      CoreLint
    | -- | @desugar-diagnostic@
      DesugarDiagnostic
    | -- | @inside-splice@
      InsideSplice
    | -- | @other-file@
      OtherFile
    | -- | @span-text-mismatch@
      SpanTextMismatch
    | -- | @literal-witness-unrecognized@
      LiteralWitnessUnrecognized
    | -- | @section-minus-ambiguity@
      SectionMinusAmbiguity
    | -- | @no-binding-id@
      NoBindingId
    | -- | @partial-occurrence@
      PartialOccurrence
    | -- | @expansion-shape-unrecognized@
      ExpansionShapeUnrecognized
    deriving stock (Bounded, Enum, Eq, Show)

-- | A region of the module that the plugin left uninstrumented, encoded with the keys @span@ and @reason@.
type SkippedRegion :: Type
data SkippedRegion = SkippedRegion
    { regionSpan :: SourceSpan
    , regionReason :: SkipReason
    }
    deriving stock (Eq, Show)

-- | Why the plugin skipped a region, encoded as the code in each constructor's documentation.
type SkipReason :: Type
data SkipReason
    = -- | @splice@: code that a splice or a quasi-quote produced.
      SpliceOutput
    | -- | @quote@: a Template Haskell quote.
      TemplateQuote
    | -- | @static@: a static form.
      StaticForm
    | -- | @arrow@: arrow notation.
      ArrowNotation
    | -- | @generated@: code that the compiler generated.
      GeneratedCode
    deriving stock (Bounded, Enum, Eq, Show)

{- | The manifest as UTF-8 JSON.
A nonempty object or array puts each member on a line of its own, indented two spaces deeper than the line that opens it.
It closes on a line at the opening line's indentation.
An empty object is @{}@ and an empty array is @[]@.
A colon and a space separate a key from its value, a comma ends every member but the last, and the output ends with one line feed.
A string escapes the quotation mark and the backslash with a backslash.
It writes U+0008, U+0009, U+000A, U+000C, and U+000D as @\\b@, @\\t@, @\\n@, @\\f@, and @\\r@.
It writes every other character below U+0020 as @\\u00@ followed by two lowercase hexadecimal digits, and keeps all other characters as their UTF-8 bytes.
Numbers are decimal integers.

The encoder orders the collections itself.
Mutants follow their start line, start column, operator, variant, end line, end column, original text, and replacement text.
Rejected candidates follow the same fields, then the reason code and the detail, with an absent replacement before any present one.
Skipped regions follow their start line, start column, end line, end column, and reason code.
Texts and codes compare by code point, and members that tie on every field keep their input order.
-}
encodeManifest :: Manifest -> ByteString
encodeManifest manifest = renderJson (manifestJson manifest)

-- | A JSON value whose objects keep their members in the order the encoder writes them.
type Json :: Type
data Json
    = JsonObject [(Text, Json)]
    | JsonArray [Json]
    | JsonString Text
    | JsonNumber Int

manifestJson :: Manifest -> Json
manifestJson manifest =
    JsonObject $
        [ ("schema", JsonNumber 1)
        , ("plugin", JsonObject [("version", JsonString (pluginVersion plugin)), ("build", JsonString (renderDigest (pluginBuild plugin)))])
        , ("session", JsonString (renderSessionDigest (manifestSession manifest)))
        , ("unit", JsonString (manifestUnit manifest))
        , ("module", JsonString (manifestModule manifest))
        , ("source", JsonObject [("path", JsonString (renderSourcePath (sourceFilePath source))), ("hash", JsonString (renderDigest (sourceFileHash source)))])
        ]
            <> outcomeJson (sourceFilePath source) (manifestOutcome manifest)
  where
    plugin :: PluginIdentity
    plugin = manifestPlugin manifest

    source :: SourceFile
    source = manifestSource manifest

outcomeJson :: SourcePath -> ModuleOutcome -> [(Text, Json)]
outcomeJson path outcome = case outcome of
    Instrumented instrumentation ->
        [ ("status", JsonString "instrumented")
        , ("mutants", JsonArray (map (mutantJson path) (sortOn mutantOrder (instrumentationMutants instrumentation))))
        , ("rejected", JsonArray (map candidateJson (sortOn candidateOrder (instrumentationRejected instrumentation))))
        , ("skipped-regions", JsonArray (map regionJson (sortOn regionOrder (instrumentationSkippedRegions instrumentation))))
        ]
    InternalError detail -> [("status", JsonString "internal-error"), ("detail", JsonString detail)]

mutantJson :: SourcePath -> MutantRecord -> Json
mutantJson path mutant =
    JsonObject
        [ ("id", JsonString (renderMutantId (mutantIdOf key)))
        , ("operator", JsonString (renderOperatorId (mutantOperator mutant)))
        , ("variant", JsonString (mutantVariant mutant))
        , ("span", spanJson (mutantSpan mutant))
        , ("original", JsonString (mutantOriginal mutant))
        , ("replacement", JsonString (mutantReplacement mutant))
        , ("declaration-path", JsonArray (map JsonString (toList (mutantDeclarationPath mutant))))
        , ("occurrences", JsonNumber (mutantOccurrences mutant))
        ]
  where
    key :: MutantKey
    key =
        MutantKey
            { keyPath = path
            , keySpan = mutantSpan mutant
            , keyOperator = mutantOperator mutant
            , keyVariant = mutantVariant mutant
            , keyOriginal = mutantOriginal mutant
            , keyReplacement = mutantReplacement mutant
            }

mutantOrder :: MutantRecord -> (Int, Int, Text, Text, Int, Int, Text, Text)
mutantOrder mutant =
    ( spanStartLine site
    , spanStartColumn site
    , renderOperatorId (mutantOperator mutant)
    , mutantVariant mutant
    , spanEndLine site
    , spanEndColumn site
    , mutantOriginal mutant
    , mutantReplacement mutant
    )
  where
    site :: SourceSpan
    site = mutantSpan mutant

candidateJson :: RejectedCandidate -> Json
candidateJson candidate =
    JsonObject $
        [ ("operator", JsonString (renderOperatorId (candidateOperator candidate)))
        , ("variant", JsonString (candidateVariant candidate))
        , ("span", spanJson (candidateSpan candidate))
        , ("original", JsonString (candidateOriginal candidate))
        ]
            <> foldMap (\replacement -> [("replacement", JsonString replacement)]) (candidateReplacement candidate)
            <> [("reason", JsonString (renderRejectionReason (candidateReason candidate))), ("detail", JsonString (candidateDetail candidate))]

candidateOrder :: RejectedCandidate -> (Int, Int, Text, Text, Int, Int, Text, Maybe Text, Text, Text)
candidateOrder candidate =
    ( spanStartLine site
    , spanStartColumn site
    , renderOperatorId (candidateOperator candidate)
    , candidateVariant candidate
    , spanEndLine site
    , spanEndColumn site
    , candidateOriginal candidate
    , candidateReplacement candidate
    , renderRejectionReason (candidateReason candidate)
    , candidateDetail candidate
    )
  where
    site :: SourceSpan
    site = candidateSpan candidate

-- | The code of a rejection reason, as the documentation of its constructor gives it.
renderRejectionReason :: RejectionReason -> Text
renderRejectionReason reason = case reason of
    ReplacementNotInScope -> "replacement-not-in-scope"
    ReplacementShadowed -> "replacement-shadowed"
    TypeMismatch -> "type-mismatch"
    CoreLint -> "core-lint"
    DesugarDiagnostic -> "desugar-diagnostic"
    InsideSplice -> "inside-splice"
    OtherFile -> "other-file"
    SpanTextMismatch -> "span-text-mismatch"
    LiteralWitnessUnrecognized -> "literal-witness-unrecognized"
    SectionMinusAmbiguity -> "section-minus-ambiguity"
    NoBindingId -> "no-binding-id"
    PartialOccurrence -> "partial-occurrence"
    ExpansionShapeUnrecognized -> "expansion-shape-unrecognized"

-- | Reads the code of a rejection reason, the inverse of 'renderRejectionReason', and gives nothing for any text that isn't exactly such a code.
parseRejectionReason :: Text -> Maybe RejectionReason
parseRejectionReason = fromCode renderRejectionReason

-- | The constructor whose code, as the renderer gives it, is exactly this text.
fromCode :: (Bounded reason, Enum reason) => (reason -> Text) -> Text -> Maybe reason
fromCode render code = find ((== code) . render) [minBound .. maxBound]

regionJson :: SkippedRegion -> Json
regionJson region = JsonObject [("span", spanJson (regionSpan region)), ("reason", JsonString (renderSkipReason (regionReason region)))]

regionOrder :: SkippedRegion -> (Int, Int, Int, Int, Text)
regionOrder region = (spanStartLine site, spanStartColumn site, spanEndLine site, spanEndColumn site, renderSkipReason (regionReason region))
  where
    site :: SourceSpan
    site = regionSpan region

-- | The code of a skip reason, as the documentation of its constructor gives it.
renderSkipReason :: SkipReason -> Text
renderSkipReason reason = case reason of
    SpliceOutput -> "splice"
    TemplateQuote -> "quote"
    StaticForm -> "static"
    ArrowNotation -> "arrow"
    GeneratedCode -> "generated"

-- | Reads the code of a skip reason, the inverse of 'renderSkipReason', and gives nothing for any text that isn't exactly such a code.
parseSkipReason :: Text -> Maybe SkipReason
parseSkipReason = fromCode renderSkipReason

spanJson :: SourceSpan -> Json
spanJson site =
    JsonObject
        [ ("start-line", JsonNumber (spanStartLine site))
        , ("start-column", JsonNumber (spanStartColumn site))
        , ("end-line", JsonNumber (spanEndLine site))
        , ("end-column", JsonNumber (spanEndColumn site))
        ]

renderJson :: Json -> ByteString
renderJson json = ByteString.toStrict (Builder.toLazyByteString (jsonAt 0 json <> "\n"))

-- | A value whose opening line starts at this depth of indentation.
jsonAt :: Int -> Json -> Builder
jsonAt depth json = case json of
    JsonObject members -> container '{' '}' [jsonString key <> ": " <> jsonAt (depth + 1) value | (key, value) <- members]
    JsonArray elements -> container '[' ']' (map (jsonAt (depth + 1)) elements)
    JsonString text -> jsonString text
    JsonNumber number -> Builder.intDec number
  where
    container :: Char -> Char -> [Builder] -> Builder
    container open close items
        | null items = Builder.char7 open <> Builder.char7 close
        | otherwise =
            Builder.char7 open
                <> "\n"
                <> mconcat (intersperse ",\n" (map (indentation (depth + 1) <>) items))
                <> "\n"
                <> indentation depth
                <> Builder.char7 close

indentation :: Int -> Builder
indentation depth = Builder.string7 (replicate (2 * depth) ' ')

jsonString :: Text -> Builder
jsonString text = Builder.char7 '\x22' <> foldMap escaped (Text.unpack text) <> Builder.char7 '\x22'
  where
    escaped :: Char -> Builder
    escaped character = case character of
        '\x22' -> "\\\x22"
        '\\' -> "\\\\"
        '\b' -> "\\b"
        '\t' -> "\\t"
        '\n' -> "\\n"
        '\f' -> "\\f"
        '\r' -> "\\r"
        _
            | character < '\x20' -> "\\u00" <> Builder.word8HexFixed (fromIntegral (ord character))
            | otherwise -> Builder.charUtf8 character
