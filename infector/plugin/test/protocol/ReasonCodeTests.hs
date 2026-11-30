{-# LANGUAGE OverloadedStrings #-}

-- | The codes of rejection reasons and skip reasons, which every manifest carries as wire format.
module ReasonCodeTests (reasonCodeTests) where

import Infector.Protocol.Manifest (
    RejectionReason (
        CoreLint,
        DesugarDiagnostic,
        ExpansionShapeUnrecognized,
        InsideSplice,
        LiteralWitnessUnrecognized,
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
    renderRejectionReason,
    renderSkipReason,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

reasonCodeTests :: TestTree
reasonCodeTests =
    testGroup
        "reason codes"
        [ spellingTests
        ]

-- | Each constructor beside its code, so a new constructor fails the table until it gets its code.
spellingTests :: TestTree
spellingTests =
    testGroup
        "spelling"
        [ testCase "renders every rejection reason as the code that manifests carry" $
            [(reason, renderRejectionReason reason) | reason <- [minBound .. maxBound]]
                @?= [ (ReplacementNotInScope, "replacement-not-in-scope")
                    , (ReplacementShadowed, "replacement-shadowed")
                    , (TypeMismatch, "type-mismatch")
                    , (CoreLint, "core-lint")
                    , (DesugarDiagnostic, "desugar-diagnostic")
                    , (InsideSplice, "inside-splice")
                    , (OtherFile, "other-file")
                    , (SpanTextMismatch, "span-text-mismatch")
                    , (LiteralWitnessUnrecognized, "literal-witness-unrecognized")
                    , (SectionMinusAmbiguity, "section-minus-ambiguity")
                    , (NoBindingId, "no-binding-id")
                    , (PartialOccurrence, "partial-occurrence")
                    , (ExpansionShapeUnrecognized, "expansion-shape-unrecognized")
                    ]
        , testCase "renders every skip reason as the code that manifests carry" $
            [(reason, renderSkipReason reason) | reason <- [minBound .. maxBound]]
                @?= [ (SpliceOutput, "splice")
                    , (TemplateQuote, "quote")
                    , (StaticForm, "static")
                    , (ArrowNotation, "arrow")
                    , (GeneratedCode, "generated")
                    ]
        ]
