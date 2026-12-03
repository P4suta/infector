{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Whether the plugin switches a candidate of a catalog's operator or rejects it, decided from values that the plugin gathered beforehand.
A candidate is a use of a variant's original method with a real source span.
-}
module Infector.Ghc.CandidateDecision (
    Variant (..),
    CandidateFacts (..),
    ScopedEntity (..),
    CandidateDecision (..),
    decideCandidate,
    rejectedSwitch,
    instrumentation,
) where

import Data.Char (isDigit)
import Data.Kind (Type)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation, instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions),
    MutantRecord (MutantRecord, mutantBoundaryOperand, mutantDeclarationPath, mutantOccurrences, mutantOperator, mutantOriginal, mutantReplacement, mutantSpan, mutantVariant),
    RejectedCandidate (RejectedCandidate, candidateDetail, candidateOperator, candidateOriginal, candidateReason, candidateReplacement, candidateSpan, candidateVariant),
    RejectionReason (OtherFile, ReplacementNotInScope, ReplacementReadsDifferently, ReplacementShadowed, SpanTextMismatch),
 )
import Infector.Protocol.MutantIdentity (
    MutantKey (MutantKey, keyOperator, keyOriginal, keyPath, keyReplacement, keySpan, keyVariant),
    OperatorId,
    SourcePath,
    SourceSpan,
    SpanRejection,
    mutantIdOf,
    sourceSpan,
 )
import Infector.Protocol.SourceText (SourceText, characterAfter, spanOffsets, spanText)

-- | A variant of the catalog's operator, by its name and the texts of its original and its replacement in the source.
type Variant :: Type
data Variant = Variant
    { variantName :: Text
    -- ^ The variant's name, such as @plus-to-minus@.
    , originalText :: Text
    -- ^ The text of the original method, such as @+@.
    , replacementText :: Text
    -- ^ The text of the replacement method, such as @-@.
    }
    deriving stock (Eq, Show)

-- | What the plugin knows about a candidate before it decides about it.
type CandidateFacts :: Type
data CandidateFacts = CandidateFacts
    { candidateFactVariant :: Variant
    , candidateStartLine :: Int
    , candidateStartColumn :: Int
    , candidateEndLine :: Int
    , candidateEndColumn :: Int
    -- ^ One past the last character.
    , candidateFile :: Text
    -- ^ The name of the file that the span names, as the span holds it.
    , candidateInOwnFile :: Bool
    -- ^ Whether the real path of that file is the module's canonical source path.
    , candidateAdjacentInfix :: Bool
    , candidateRightSectionOperator :: Bool
    -- ^ Whether the candidate is the operator of a right section.
    , candidateLexedSource :: Bool
    {- ^ Whether the module's summary holds the buffer that GHC lexed and that buffer equals the source text that the plugin read again.
    The plugin drops one leading byte order mark from that text and reads the buffer from GHC's current position.
    The buffer never holds such a mark, since GHC leaves its bytes out of the buffer and keeps the current position at the buffer's start.
    A summary without a buffer gives false, so its module's candidates count as preprocessed.
    -}
    , candidateBufferSpan :: Maybe (Int, Int)
    -- ^ The start and the end of the occurrence's span in that buffer, in code points, or nothing when the span has none.
    , candidateLexicalNegation :: Bool
    -- ^ Whether the module enables @LexicalNegation@.
    , candidateNegativeLiterals :: Bool
    -- ^ Whether the module enables @NegativeLiterals@.
    , candidateReplacementEntities :: [ScopedEntity]
    -- ^ The entities that the replacement's spelling names, unqualified, in the module's top-level scope.
    , candidateReplacementBound :: Bool
    -- ^ Whether the enclosing top-level declaration binds a name with the replacement's spelling anywhere inside it.
    , candidateBoundaryOperand :: Maybe Text
    , candidateDeclarations :: NonEmpty Text
    -- ^ The names of the declarations that enclose the candidate, outermost first.
    }
    deriving stock (Show)

-- | An entity that a spelling names in a module's top-level scope.
type ScopedEntity :: Type
data ScopedEntity = ScopedEntity
    { entityIsReplacement :: Bool
    -- ^ Whether the entity is the replacement method that the candidate's mutant calls.
    , entityModule :: Text
    -- ^ The name of the module that defines the entity.
    }
    deriving stock (Show)

-- | What the plugin does with a candidate.
type CandidateDecision :: Type
data CandidateDecision
    = -- | It switches the candidate as the mutant with this key, whose declaration path this is.
      Switch MutantKey (NonEmpty Text) (Maybe Text)
    | -- | It rejects the candidate.
      Reject RejectedCandidate
    deriving stock (Show)

{- | The decision about a candidate of the operator in the module whose source file has this source path and this text.
Six checks run in a fixed order, and the first one that fails decides.

First, a span that names another file gives @other-file@ with the file's name as the detail.
Then a span whose text isn't exactly the operator gives @span-text-mismatch@ with the text at the span as the original text.
A span that covers no text gives the same, and the detail of both is empty.

Then the candidate must stand in its place, which takes two conditions.
The buffer that GHC lexed must equal the source text that the plugin read again, without a leading byte order mark.
A module whose summary holds no buffer fails that condition.
The start and the end of the occurrence's span in that buffer must equal the offsets that @spanOffsets@ gives for the reported span.
A candidate out of its place gives @span-text-mismatch@ with the text at the span as the original text and no replacement.
Its detail is @preprocessed@ when the buffer differs from the text.
It's @displaced@ when the offsets differ or the occurrence has no span in the buffer.

Then the replacement's text must read as an operator at the occurrence.
A candidate that fails gives @replacement-reads-differently@ with the operator as the original text and the replacement's text as the replacement.
Without @LexicalNegation@, the plus sign of a right section fails with the detail @section@, because the patched section would be a negative number.
Under @LexicalNegation@, the patched section is a right section of the minus sign, so the negation rule alone judges a right section there.
The negation rule applies to a candidate whose replacement's text is @-@, and it fails such a candidate with the detail @negation@.
Under @LexicalNegation@, it fails unless the character right after the span is a space, a tab, a closing parenthesis, or the end of the line.
The end of a line is a line feed, a carriage return before a line feed, or the end of the file.
A carriage return that no line feed follows counts as a character of the line, so the candidate before it fails, and no test holds that edge.
Under @NegativeLiterals@ without @LexicalNegation@, it fails only when that character is an ASCII digit, since the patched text would read as a negative literal.
Without both extensions, it rejects nothing.
A left section stays a candidate when its closing parenthesis, a space, a tab, or the end of the line follows the operator.
The rule is conservative on purpose under @LexicalNegation@, so it also rejects @a+b@ and @a +{- c -}b@, whose patched texts would still be subtractions.
It also rejects a left section whose operator a comment follows, as in a left section that ends with @+{- c -}@ before its closing parenthesis.
The rule looks at the one character after the span, whatever section holds the operator.
GHC's own predicate for a prefix occurrence would keep them, and later work may use it.

Then the replacement's spelling, unqualified, must resolve in the module's top-level scope to exactly one entity, the variant's replacement method.
The entities that count are all that an unqualified use of the spelling as a variable in an expression can name in the module.
A record field's selector counts where the module has it as a function, also when the module imports the field.
A candidate that fails gives @replacement-not-in-scope@ with the operator as the original text and the replacement's text as the replacement.
Its detail is empty when no entity has the spelling.
Otherwise it names the modules that define the entities found, in ascending order and joined by a comma and a space.
The order compares the names as text, and a module that defines two of the entities appears twice.

Last, the enclosing top-level declaration must bind no name with the replacement's spelling anywhere inside it.
A top-level declaration is one element of the module's typechecked bindings.
Declarations that call each other without type signatures thus form one declaration, and their bindings count together.
The rule over-rejects there on purpose, since a binding of one member rejects a candidate of the other.
The rule is conservative on purpose, so a binding counts also where its scope doesn't cover the candidate.
The plugin counts the spelling of every local variable inside the declaration, and a use of an entity that the module defines binds nothing.
Where such an entity has the replacement's spelling as a variable, the scope check rejects already.
Every binding counts, also one in a form that the traversal doesn't enter, such as a statement of a @do@ block, or one that a record wildcard makes.
A candidate that fails gives @replacement-shadowed@ with the same original text and replacement and an empty detail.
Every other candidate goes on to the validation that @mkPlugin@ describes, and it switches when that passes.
No decision looks at another candidate, so a candidate in its place switches also when a displaced candidate reports the same span.
Left with the reason when the candidate's lines and columns make no source span.
-}
decideCandidate :: OperatorId -> SourcePath -> SourceText -> CandidateFacts -> Either SpanRejection CandidateDecision
decideCandidate operator path text facts =
    decided <$> sourceSpan (candidateStartLine facts) (candidateStartColumn facts) (candidateEndLine facts) (candidateEndColumn facts)
  where
    variant :: Variant
    variant = candidateFactVariant facts

    decided :: SourceSpan -> CandidateDecision
    decided site
        | not (candidateInOwnFile facts) = rejected site "" Nothing OtherFile (candidateFile facts)
        | found /= Just (originalText variant) = rejected site (fromMaybe "" found) Nothing SpanTextMismatch ""
        | not (candidateLexedSource facts) = rejected site (originalText variant) Nothing SpanTextMismatch "preprocessed"
        | not inPlace = rejected site (originalText variant) Nothing SpanTextMismatch "displaced"
        | candidateAdjacentInfix facts && originalText variant `elem` ["&&", "||"] =
            rejected site (originalText variant) (Just (replacementText variant)) ReplacementReadsDifferently "fixity"
        | candidateRightSectionOperator facts && replacementText variant == "-" && not (candidateLexicalNegation facts) =
            rejected site (originalText variant) (Just (replacementText variant)) ReplacementReadsDifferently "section"
        | replacementText variant == "-" && readsAsNegation =
            rejected site (originalText variant) (Just (replacementText variant)) ReplacementReadsDifferently "negation"
        | not resolvesToReplacement =
            rejected site (originalText variant) (Just (replacementText variant)) ReplacementNotInScope (Text.intercalate ", " (sort (map entityModule entities)))
        | candidateReplacementBound facts = rejected site (originalText variant) (Just (replacementText variant)) ReplacementShadowed ""
        | otherwise =
            Switch
                MutantKey
                    { keyPath = path
                    , keySpan = site
                    , keyOperator = operator
                    , keyVariant = variantName variant
                    , keyOriginal = originalText variant
                    , keyReplacement = replacementText variant
                    }
                (candidateDeclarations facts)
                (candidateBoundaryOperand facts)
      where
        found :: Maybe Text
        found = spanText text site

        -- Whether the occurrence's span in the buffer that GHC lexed holds the offsets of the reported span.
        inPlace :: Bool
        inPlace = case candidateBufferSpan facts of
            Just offsets -> Just offsets == spanOffsets text site
            Nothing -> False

        -- Whether the patched minus sign could read as a prefix negation or a negative literal.
        readsAsNegation :: Bool
        readsAsNegation
            | candidateLexicalNegation facts = following `notElem` [Nothing, Just ' ', Just '\t', Just ')']
            | candidateNegativeLiterals facts = maybe False isDigit following
            | otherwise = False

        -- The character right after the candidate's span, or nothing at the end of its line.
        following :: Maybe Char
        following = characterAfter text site

        entities :: [ScopedEntity]
        entities = candidateReplacementEntities facts

        -- Whether the replacement's spelling names exactly one entity, the method of the mutant.
        resolvesToReplacement :: Bool
        resolvesToReplacement = case entities of
            [entity] -> entityIsReplacement entity
            _ -> False

    rejected :: SourceSpan -> Text -> Maybe Text -> RejectionReason -> Text -> CandidateDecision
    rejected site original replacement reason detail =
        Reject
            RejectedCandidate
                { candidateOperator = operator
                , candidateVariant = variantName variant
                , candidateSpan = site
                , candidateOriginal = original
                , candidateReplacement = replacement
                , candidateReason = reason
                , candidateDetail = detail
                }

{- | The rejection of a candidate that the decision switched, for a reason that a later check found.
It holds the key's original text and replacement and an empty detail.
-}
rejectedSwitch :: RejectionReason -> MutantKey -> CandidateDecision
rejectedSwitch reason key =
    Reject
        RejectedCandidate
            { candidateOperator = keyOperator key
            , candidateVariant = keyVariant key
            , candidateSpan = keySpan key
            , candidateOriginal = keyOriginal key
            , candidateReplacement = Just (keyReplacement key)
            , candidateReason = reason
            , candidateDetail = ""
            }

{- | The collections of an instrumented module whose candidates the plugin decided this way.
Switches that share a mutant's id make one mutant that counts them, with the declaration path of the first of them.
-}
instrumentation :: [CandidateDecision] -> Instrumentation
instrumentation decisions =
    Instrumentation
        { instrumentationMutants = Map.elems (Map.fromListWith counted [(mutantIdOf key, mutant key declarations operand) | Switch key declarations operand <- decisions])
        , instrumentationRejected = [candidate | Reject candidate <- decisions]
        , instrumentationSkippedRegions = []
        }
  where
    counted :: MutantRecord -> MutantRecord -> MutantRecord
    counted later earlier = earlier{mutantOccurrences = mutantOccurrences earlier + mutantOccurrences later}

    mutant :: MutantKey -> NonEmpty Text -> Maybe Text -> MutantRecord
    mutant key declarations operand =
        MutantRecord
            { mutantOperator = keyOperator key
            , mutantVariant = keyVariant key
            , mutantSpan = keySpan key
            , mutantOriginal = keyOriginal key
            , mutantReplacement = keyReplacement key
            , mutantDeclarationPath = declarations
            , mutantOccurrences = 1
            , mutantBoundaryOperand = operand
            }
