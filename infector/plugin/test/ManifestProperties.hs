{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A property that parses the encoding of generated manifests with aeson and compares the result with a JSON model of the same manifest.
The model states the key names, the codes, the derived ids, and the order of each collection without the encoder's help.
-}
module ManifestProperties (manifestProperties) where

import Data.Aeson (Value, eitherDecodeStrict, object, (.=))
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Generators (buildOperator, buildSourcePath, buildSpan, genKebabCase, genSourcePath, genSpanBounds, genText, genVariant)
import Hedgehog (Gen, Property, PropertyT, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.Manifest (
    Manifest (
        Manifest,
        manifestModule,
        manifestMutants,
        manifestPlugin,
        manifestRejected,
        manifestSession,
        manifestSkippedRegions,
        manifestSource,
        manifestStatistics,
        manifestStatus,
        manifestStatusDetail,
        manifestUnit
    ),
    ModuleStatus (Instrumented, InternalError, Skipped),
    MutantRecord (
        MutantRecord,
        mutantBinding,
        mutantDeclarationPath,
        mutantOccurrences,
        mutantOperator,
        mutantOriginal,
        mutantReplacement,
        mutantSpan,
        mutantVariant
    ),
    PluginIdentity (PluginIdentity, pluginBuild, pluginVersion),
    RejectedCandidate (
        RejectedCandidate,
        candidateDetail,
        candidateOperator,
        candidateOriginal,
        candidateReason,
        candidateReplacement,
        candidateSpan,
        candidateVariant
    ),
    RejectionReason (
        CoreLint,
        DesugarDiagnostic,
        ExpansionShapeUnrecognised,
        InsideSplice,
        LiteralWitnessUnrecognised,
        NoBindingId,
        OtherFile,
        PartialOccurrence,
        ReplacementNotInScope,
        ReplacementShadowed,
        SectionMinusAmbiguity,
        SpanTextMismatch,
        TypeMismatch
    ),
    SkipReason (ArrowNotation, GeneratedCode, SpliceOutput, StaticForm, TemplateQuote),
    SkippedRegion (SkippedRegion, regionReason, regionSpan),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    Statistics (Statistics, statisticsAccepted, statisticsCandidates, statisticsRejected),
    encodeManifest,
 )
import Infector.Protocol.MutantIdentity (
    MutantKey (MutantKey),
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
import Infector.Protocol.Session (renderSessionDigest, sessionDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

manifestProperties :: TestTree
manifestProperties =
    testGroup
        "properties"
        [ testProperty "parses the encoding of every generated manifest as JSON with the same field values" encodingParsesAsModel
        ]

encodingParsesAsModel :: Property
encodingParsesAsModel = property $ do
    session <- sessionDigest . encodeUtf8 <$> forAll genText
    version <- forAll genText
    build <- forAll genText
    unit <- forAll genText
    moduleName <- forAll genText
    path <- buildSourcePath =<< forAll genSourcePath
    hash <- forAll genText
    status <- forAll Gen.enumBounded
    detail <- forAll (Gen.maybe genText)
    mutants <- traverse buildMutant =<< forAll (Gen.list (Range.linear 0 8) genRawMutant)
    rejected <- traverse buildCandidate =<< forAll (Gen.list (Range.linear 0 8) genRawCandidate)
    regions <- traverse buildRegion =<< forAll (Gen.list (Range.linear 0 6) ((,) <$> genCrowdedBounds <*> Gen.enumBounded))
    statistics <- forAll (Statistics <$> count <*> count <*> count)
    let manifest =
            Manifest
                { manifestPlugin = PluginIdentity{pluginVersion = version, pluginBuild = build}
                , manifestSession = session
                , manifestUnit = unit
                , manifestModule = moduleName
                , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = hash}
                , manifestStatus = status
                , manifestStatusDetail = detail
                , manifestMutants = mutants
                , manifestRejected = rejected
                , manifestSkippedRegions = regions
                , manifestStatistics = statistics
                }
        bytes = encodeManifest manifest
    ByteString.takeEnd 2 bytes === "}\n"
    decoded <- evalEither (eitherDecodeStrict @Value bytes)
    decoded === model manifest
  where
    count :: Gen Int
    count = Gen.int (Range.linear 0 100)

-- | The JSON value that the encoding of a manifest must parse as.
model :: Manifest -> Value
model manifest =
    object $
        [ "schema" .= (1 :: Int)
        , "plugin" .= object ["version" .= pluginVersion plugin, "build" .= pluginBuild plugin]
        , "session" .= renderSessionDigest (manifestSession manifest)
        , "unit" .= manifestUnit manifest
        , "module" .= manifestModule manifest
        , "source" .= object ["path" .= renderSourcePath path, "hash" .= sourceFileHash source]
        , "status" .= statusCode (manifestStatus manifest)
        ]
            <> ["detail" .= detail | Just detail <- [manifestStatusDetail manifest]]
            <> [ "mutants" .= map (mutantModel path) (sortOn mutantOrder (manifestMutants manifest))
               , "rejected" .= map candidateModel (sortOn candidateOrder (manifestRejected manifest))
               , "skipped-regions" .= map regionModel (sortOn regionOrder (manifestSkippedRegions manifest))
               , "statistics"
                    .= object
                        [ "candidates" .= statisticsCandidates statistics
                        , "accepted" .= statisticsAccepted statistics
                        , "rejected" .= statisticsRejected statistics
                        ]
               ]
  where
    plugin = manifestPlugin manifest
    source = manifestSource manifest
    path = sourceFilePath source
    statistics = manifestStatistics manifest

mutantModel :: SourcePath -> MutantRecord -> Value
mutantModel path mutant =
    object
        [ "id" .= renderMutantId (mutantIdOf key)
        , "operator" .= renderOperatorId (mutantOperator mutant)
        , "variant" .= mutantVariant mutant
        , "span" .= spanModel (mutantSpan mutant)
        , "original" .= mutantOriginal mutant
        , "replacement" .= mutantReplacement mutant
        , "binding" .= mutantBinding mutant
        , "declaration-path" .= mutantDeclarationPath mutant
        , "occurrences" .= mutantOccurrences mutant
        ]
  where
    key = MutantKey path (mutantSpan mutant) (mutantOperator mutant) (mutantVariant mutant) (mutantOriginal mutant) (mutantReplacement mutant)

candidateModel :: RejectedCandidate -> Value
candidateModel candidate =
    object $
        [ "operator" .= renderOperatorId (candidateOperator candidate)
        , "variant" .= candidateVariant candidate
        , "span" .= spanModel (candidateSpan candidate)
        , "original" .= candidateOriginal candidate
        ]
            <> ["replacement" .= replacement | Just replacement <- [candidateReplacement candidate]]
            <> ["reason" .= reasonCode (candidateReason candidate), "detail" .= candidateDetail candidate]

regionModel :: SkippedRegion -> Value
regionModel region = object ["span" .= spanModel (regionSpan region), "reason" .= skipCode (regionReason region)]

spanModel :: SourceSpan -> Value
spanModel siteSpan =
    object
        [ "start-line" .= spanStartLine siteSpan
        , "start-column" .= spanStartColumn siteSpan
        , "end-line" .= spanEndLine siteSpan
        , "end-column" .= spanEndColumn siteSpan
        ]

mutantOrder :: MutantRecord -> (Int, Int, Text, Text, Int, Int, Text, Text)
mutantOrder mutant =
    ( spanStartLine siteSpan
    , spanStartColumn siteSpan
    , renderOperatorId (mutantOperator mutant)
    , mutantVariant mutant
    , spanEndLine siteSpan
    , spanEndColumn siteSpan
    , mutantOriginal mutant
    , mutantReplacement mutant
    )
  where
    siteSpan = mutantSpan mutant

candidateOrder :: RejectedCandidate -> (Int, Int, Text, Text, Int, Int, Text, Maybe Text, Text, Text)
candidateOrder candidate =
    ( spanStartLine siteSpan
    , spanStartColumn siteSpan
    , renderOperatorId (candidateOperator candidate)
    , candidateVariant candidate
    , spanEndLine siteSpan
    , spanEndColumn siteSpan
    , candidateOriginal candidate
    , candidateReplacement candidate
    , reasonCode (candidateReason candidate)
    , candidateDetail candidate
    )
  where
    siteSpan = candidateSpan candidate

regionOrder :: SkippedRegion -> (Int, Int, Int, Int, Text)
regionOrder region =
    (spanStartLine siteSpan, spanStartColumn siteSpan, spanEndLine siteSpan, spanEndColumn siteSpan, skipCode (regionReason region))
  where
    siteSpan = regionSpan region

statusCode :: ModuleStatus -> Text
statusCode status = case status of
    Instrumented -> "instrumented"
    Skipped -> "skipped"
    InternalError -> "internal-error"

reasonCode :: RejectionReason -> Text
reasonCode reason = case reason of
    ReplacementNotInScope -> "replacement-not-in-scope"
    ReplacementShadowed -> "replacement-shadowed"
    TypeMismatch -> "type-mismatch"
    CoreLint -> "core-lint"
    DesugarDiagnostic -> "desugar-diagnostic"
    InsideSplice -> "inside-splice"
    OtherFile -> "other-file"
    SpanTextMismatch -> "span-text-mismatch"
    LiteralWitnessUnrecognised -> "literal-witness-unrecognised"
    SectionMinusAmbiguity -> "section-minus-ambiguity"
    NoBindingId -> "no-binding-id"
    PartialOccurrence -> "partial-occurrence"
    ExpansionShapeUnrecognised -> "expansion-shape-unrecognised"

skipCode :: SkipReason -> Text
skipCode reason = case reason of
    SpliceOutput -> "splice"
    TemplateQuote -> "quote"
    StaticForm -> "static"
    ArrowNotation -> "arrow"
    GeneratedCode -> "generated"

type RawMutant :: Type
data RawMutant = RawMutant
    { rawMutantBounds :: (Int, Int, Int, Int)
    , rawMutantOperator :: Text
    , rawMutantVariant :: Text
    , rawMutantOriginal :: Text
    , rawMutantReplacement :: Text
    , rawMutantBinding :: Text
    , rawMutantDeclarationPath :: [Text]
    , rawMutantOccurrences :: Int
    }
    deriving stock (Show)

type RawCandidate :: Type
data RawCandidate = RawCandidate
    { rawCandidateBounds :: (Int, Int, Int, Int)
    , rawCandidateOperator :: Text
    , rawCandidateVariant :: Text
    , rawCandidateOriginal :: Text
    , rawCandidateReplacement :: Maybe Text
    , rawCandidateReason :: RejectionReason
    , rawCandidateDetail :: Text
    }
    deriving stock (Show)

genRawMutant :: Gen RawMutant
genRawMutant =
    RawMutant
        <$> genCrowdedBounds
        <*> genCrowdedOperator
        <*> genCrowdedVariant
        <*> genCrowdedText
        <*> genCrowdedText
        <*> genText
        <*> Gen.list (Range.linear 0 3) genText
        <*> Gen.int (Range.linear 1 5)

genRawCandidate :: Gen RawCandidate
genRawCandidate =
    RawCandidate
        <$> genCrowdedBounds
        <*> genCrowdedOperator
        <*> genCrowdedVariant
        <*> genCrowdedText
        <*> Gen.maybe genCrowdedText
        <*> Gen.enumBounded
        <*> genCrowdedText

-- | Mostly spans from a small pool, so members often tie on their first fields and the later fields decide their order.
genCrowdedBounds :: Gen (Int, Int, Int, Int)
genCrowdedBounds = Gen.frequency [(1, genSpanBounds), (2, Gen.element [(1, 1, 1, 2), (1, 1, 1, 5), (1, 1, 2, 1), (1, 3, 1, 4), (2, 1, 2, 2), (10, 1, 10, 2)])]

genCrowdedOperator :: Gen Text
genCrowdedOperator = Gen.frequency [(1, genKebabCase), (2, Gen.element ["arithmetic-operator", "comparison-boundary", "integer-literal"])]

genCrowdedVariant :: Gen Text
genCrowdedVariant = Gen.frequency [(1, genVariant), (2, Gen.element ["", "a", "b"])]

genCrowdedText :: Gen Text
genCrowdedText = Gen.frequency [(1, genText), (2, Gen.element ["", "+", "-", "0"])]

buildMutant :: RawMutant -> PropertyT IO MutantRecord
buildMutant raw = do
    operator <- buildOperator (rawMutantOperator raw)
    siteSpan <- buildSpan (rawMutantBounds raw)
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = rawMutantVariant raw
            , mutantSpan = siteSpan
            , mutantOriginal = rawMutantOriginal raw
            , mutantReplacement = rawMutantReplacement raw
            , mutantBinding = rawMutantBinding raw
            , mutantDeclarationPath = rawMutantDeclarationPath raw
            , mutantOccurrences = rawMutantOccurrences raw
            }

buildCandidate :: RawCandidate -> PropertyT IO RejectedCandidate
buildCandidate raw = do
    operator <- buildOperator (rawCandidateOperator raw)
    siteSpan <- buildSpan (rawCandidateBounds raw)
    pure
        RejectedCandidate
            { candidateOperator = operator
            , candidateVariant = rawCandidateVariant raw
            , candidateSpan = siteSpan
            , candidateOriginal = rawCandidateOriginal raw
            , candidateReplacement = rawCandidateReplacement raw
            , candidateReason = rawCandidateReason raw
            , candidateDetail = rawCandidateDetail raw
            }

buildRegion :: ((Int, Int, Int, Int), SkipReason) -> PropertyT IO SkippedRegion
buildRegion (regionBounds, reason) = do
    region <- buildSpan regionBounds
    pure SkippedRegion{regionSpan = region, regionReason = reason}
