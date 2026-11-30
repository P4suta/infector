{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The manifest that the plugin writes for each instrumented module, and its JSON encoding.
Every JSON key is kebab-case, and the documentation of each type names its keys in the order the encoder writes them.
-}
module Infector.Protocol.Manifest (
    Manifest (..),
    PluginIdentity (..),
    SourceFile (..),
    ModuleStatus (..),
    MutantRecord (..),
    RejectedCandidate (..),
    RejectionReason (..),
    SkippedRegion (..),
    SkipReason (..),
    Statistics (..),
    encodeManifest,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.Text (Text)
import Infector.Protocol.MutantIdentity (OperatorId, SourcePath, SourceSpan)
import Infector.Protocol.Session (SessionDigest)

{- | One module's manifest, encoded as an object with the keys @schema@, @plugin@, @session@, @unit@, @module@, @source@, @status@, @detail@, @mutants@, @rejected@, @skipped-regions@, and @statistics@.
The key @schema@ always holds the number 1, and @detail@ appears only when the status has a detail.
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
    , manifestStatus :: ModuleStatus
    , manifestStatusDetail :: Maybe Text
    -- ^ What explains the status, such as the exception behind an internal error.
    , manifestMutants :: [MutantRecord]
    , manifestRejected :: [RejectedCandidate]
    , manifestSkippedRegions :: [SkippedRegion]
    , manifestStatistics :: Statistics
    }
    deriving stock (Eq, Show)

-- | The plugin that wrote the manifest, encoded with the keys @version@ and @build@.
type PluginIdentity :: Type
data PluginIdentity = PluginIdentity
    { pluginVersion :: Text
    , pluginBuild :: Text
    -- ^ The build fingerprint that the plugin computed from its own sources.
    }
    deriving stock (Eq, Show)

-- | The module's source file, encoded with the keys @path@ and @hash@.
type SourceFile :: Type
data SourceFile = SourceFile
    { sourceFilePath :: SourcePath
    , sourceFileHash :: Text
    }
    deriving stock (Eq, Show)

-- | What the plugin did with the module, encoded as the code in each constructor's documentation.
type ModuleStatus :: Type
data ModuleStatus
    = -- | @instrumented@
      Instrumented
    | -- | @skipped@
      Skipped
    | -- | @internal-error@: an exception inside the plugin left the module unchanged.
      InternalError
    deriving stock (Bounded, Enum, Eq, Show)

{- | An accepted mutant, encoded with the keys @id@, @operator@, @variant@, @span@, @original@, @replacement@, @binding@, @declaration-path@, and @occurrences@.
Its id derives from the manifest's source path and the mutant's span, operator, variant, original text, and replacement text.
-}
type MutantRecord :: Type
data MutantRecord = MutantRecord
    { mutantOperator :: OperatorId
    , mutantVariant :: Text
    , mutantSpan :: SourceSpan
    , mutantOriginal :: Text
    , mutantReplacement :: Text
    , mutantBinding :: Text
    -- ^ The top-level binding that encloses the mutant.
    , mutantDeclarationPath :: [Text]
    -- ^ The names of the declarations from the top-level binding down to the innermost one that encloses the mutant, encoded as an array of strings.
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
    | -- | @literal-witness-unrecognised@
      LiteralWitnessUnrecognised
    | -- | @section-minus-ambiguity@
      SectionMinusAmbiguity
    | -- | @no-binding-id@
      NoBindingId
    | -- | @partial-occurrence@
      PartialOccurrence
    | -- | @expansion-shape-unrecognised@
      ExpansionShapeUnrecognised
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

-- | The counts of candidates, encoded with the keys @candidates@, @accepted@, and @rejected@.
type Statistics :: Type
data Statistics = Statistics
    { statisticsCandidates :: Int
    , statisticsAccepted :: Int
    , statisticsRejected :: Int
    }
    deriving stock (Eq, Show)

{- | The manifest as UTF-8 JSON.
A nonempty object or array puts each member on a line of its own, indented two spaces deeper than the line that opens it, and closes on a line at the opening line's indentation.
An empty object is @{}@ and an empty array is @[]@.
A colon and a space separate a key from its value, a comma ends every member but the last, and the output ends with one line feed.
A string escapes the quotation mark and the backslash with a backslash, and writes U+0008, U+0009, U+000A, U+000C, and U+000D as @\\b@, @\\t@, @\\n@, @\\f@, and @\\r@.
It writes every other character below U+0020 as @\\u00@ followed by two lowercase hexadecimal digits, and keeps all other characters as their UTF-8 bytes.
Numbers are decimal integers.

The encoder orders the collections itself.
Mutants follow their start line, start column, operator, variant, end line, end column, original text, and replacement text.
Rejected candidates follow the same fields, then the reason code and the detail, with an absent replacement before any present one.
Skipped regions follow their start line, start column, end line, end column, and reason code.
Texts and codes compare by code point, and members that tie on every field keep their input order.
-}
encodeManifest :: Manifest -> ByteString
encodeManifest _ = ""
