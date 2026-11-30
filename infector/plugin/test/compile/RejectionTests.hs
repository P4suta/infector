{-# LANGUAGE OverloadedStrings #-}

{- | The candidates that the plugin rejects in this cycle, each in a module that also holds an accepted plus sign.
A span whose text isn't exactly the operator gives @span-text-mismatch@, and a span that names another file gives @other-file@.
The plus sign of a right section gives @section-minus-ambiguity@.
-}
module RejectionTests (rejectionTests) where

import Data.Foldable (for_)
import Data.Text qualified as Text
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import Infector.Protocol.Manifest (RejectedCandidate, RejectionReason (OtherFile, SectionMinusAmbiguity, SpanTextMismatch))
import PluginSessions (assertOnlyManifest)
import SwitchBuilds (activeEnvironment, buildInstrumented, moduleManifest, printing, runProgram)
import SwitchPrograms (
    Occurrence (Occurrence, occurrenceFile),
    Program (programBaseline),
    Site (siteOccurrence, siteVariant),
    Variant (PlusToMinus),
    activeLines,
    beyondFilePlus,
    mutantIdFor,
    mutantRecord,
    prefixPlus,
    qualifiedPlus,
    rejectedCandidate,
    rejectionSites,
    rejections,
    rightSectionPlus,
    shiftedPlus,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

rejectionTests :: Harness -> TestTree
rejectionTests harness =
    testGroup "rejections" $
        [ manifestTest
            harness
            "rejects a prefix use and a qualified use as span-text-mismatch with the text at the span, beside an accepted plus sign"
            "TextMismatch"
            [ rejectedCandidate PlusToMinus prefixPlus "(+)" Nothing SpanTextMismatch ""
            , rejectedCandidate PlusToMinus qualifiedPlus "P.+" Nothing SpanTextMismatch ""
            ]
        , manifestTest
            harness
            "rejects the plus sign of a right section as section-minus-ambiguity and accepts the one of a left section"
            "RightSection"
            [rejectedCandidate PlusToMinus rightSectionPlus "+" (Just "-") SectionMinusAmbiguity ""]
        , manifestTest
            harness
            "rejects a plus sign whose span names another file as other-file with that file as the detail, beside an accepted plus sign"
            "OtherFile"
            [rejectedCandidate PlusToMinus afterPragmaPlus "" Nothing OtherFile "other.hs"]
        , manifestTest
            harness
            "rejects a plus sign whose span in the module's own file covers no text or other text as span-text-mismatch, beside an accepted plus sign"
            "SameFile"
            [ rejectedCandidate PlusToMinus beyondFilePlus "" Nothing SpanTextMismatch ""
            , rejectedCandidate PlusToMinus shiftedPlus "e" Nothing SpanTextMismatch ""
            ]
        ]
            <> [behaviourTest harness optimisation | optimisation <- [minBound .. maxBound]]

{- | With every module of the fixture mutable, a run without a variable prints the baseline.
The right section and the two spans after the pragmas of the own file each have the id of a would-be plus-to-minus mutant.
A run with each of those ids prints the baseline too.
A run with an accepted site's id changes that site's line alone, so each rejected site's line stays unchanged in every run.
-}
behaviourTest :: Harness -> Optimisation -> TestTree
behaviourTest harness optimisation =
    testCase ("never switches a rejected candidate, while each accepted site switches when active, at " <> show optimisation) . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace optimisation rejections ["OtherFile.hs", "RightSection.hs", "SameFile.hs", "TextMismatch.hs"]
        plain <- runProgram workspace []
        plain @?= printing (programBaseline rejections)
        for_ [rightSectionPlus, beyondFilePlus, shiftedPlus] $ \occurrence -> do
            rejected <- mutantIdFor PlusToMinus occurrence
            run <- runProgram workspace (activeEnvironment rejected)
            assertEqual ("the run with the id of the rejected candidate at " <> show occurrence) (printing (programBaseline rejections)) run
        for_ rejectionSites $ \site -> do
            mutant <- mutantIdFor (siteVariant site) (siteOccurrence site)
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines rejections site)

{- | The plus sign after the line pragma of 'rejections', at the line and the columns that GHC reported for it in the file that the pragma names.
Its physical position in @OtherFile.hs@ is line 7 and column 19.
-}
afterPragmaPlus :: Occurrence
afterPragmaPlus = Occurrence "other.hs" 101 19 20 ""

{- | The session makes only the module with this name mutable, and its manifest lists its accepted site and exactly these rejected candidates.
Each rejected candidate has the operator, the variant, the span, the original text, the replacement if any, the reason, and the detail.
-}
manifestTest :: Harness -> String -> String -> [IO RejectedCandidate] -> TestTree
manifestTest harness description moduleName rejected =
    testCase description . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 rejections [file]
        mutants <- traverse mutantRecord [site | site <- rejectionSites, occurrenceFile (siteOccurrence site) == file]
        candidates <- sequence rejected
        assertOnlyManifest workspace result moduleName =<< moduleManifest workspace session rejections (Text.pack moduleName) file mutants candidates
  where
    file :: FilePath
    file = moduleName <> ".hs"
