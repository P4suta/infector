{-# LANGUAGE OverloadedStrings #-}

-- | The encoder of the native report, compared with a golden file written by hand from the format's rules.
module ReportTests (reportTests) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.Report (
    Report (Report, reportFiles, reportSuites),
    ReportedMutant (ReportedMutant),
    SuiteRecord (SuiteRecord, suiteCabalEnvironment, suiteCabalRemoved, suiteCabalSearchPaths, suiteExecutable, suiteWorkingDirectory),
    encodeReport,
 )
import Infector.Core.Result (MutantStatus (Ignored, Killed, NotReached, Survived, Timeout))
import Infector.Core.SearchPath (SearchPathItem (AddedSegment, InheritedSegment, InheritedValue))
import Infector.Protocol.Manifest (
    MutantRecord (
        MutantRecord,
        mutantDeclarationPath,
        mutantOccurrences,
        mutantOperator,
        mutantOriginal,
        mutantReplacement,
        mutantSpan,
        mutantVariant
    ),
 )
import Infector.Protocol.MutantIdentity (parseOperatorId, parseSourcePath, sourceSpan)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import ToolFixtures (readToolFixture)

reportTests :: TestTree
reportTests =
    testGroup
        "report"
        [ testCase "encodes the example report as the golden file infector/fixtures/reports/example.json" $ do
            golden <- readToolFixture "reports/example.json"
            report <- exampleReport
            encodeReport report @?= golden
        ]

{- | Two suites, one with all three types of search-path items and two removed names, and three files, one of them without mutants.
The mutants of @src/Layout.hs@ arrive out of their order, and a survived and a not-reached mutant make the exit code 1.
-}
exampleReport :: IO Report
exampleReport = do
    mainPath <- valid (parseSourcePath "app/Main.hs")
    layoutPath <- valid (parseSourcePath "src/Layout.hs")
    internalPath <- valid (parseSourcePath "src/Layout/Internal.hs")
    notReached <- mutant (5, 14, 5, 15) "plus-to-minus" "+" "-"
    killed <- mutant (6, 28, 6, 29) "plus-to-minus" "+" "-"
    survived <- mutant (9, 15, 9, 16) "minus-to-plus" "-" "+"
    timedOut <- mutant (12, 20, 12, 21) "plus-to-minus" "+" "-"
    ignored <- mutant (15, 9, 15, 10) "plus-to-minus" "+" "-"
    pure
        Report
            { reportSuites =
                Map.fromList
                    [ ("layout:test:layout-test", testSuite)
                    , ("layout:test:layout-doctest", doctestSuite)
                    ]
            , reportFiles =
                Map.fromList
                    [ (layoutPath, [ReportedMutant timedOut Timeout, ReportedMutant killed Killed, ReportedMutant ignored Ignored, ReportedMutant survived Survived])
                    , (internalPath, [])
                    , (mainPath, [ReportedMutant notReached NotReached])
                    ]
            }
  where
    testSuite :: SuiteRecord
    testSuite =
        SuiteRecord
            { suiteExecutable = Text.unpack (buildDirectory <> "/t/layout-test/build/layout-test/layout-test")
            , suiteWorkingDirectory = "/work/layout"
            , suiteCabalEnvironment = Map.fromList [("layout_datadir", "/work/layout/."), ("HASKELL_DIST_DIR", relativeBuildDirectory <> "/t/layout-test")]
            , suiteCabalSearchPaths =
                Map.fromList
                    [ ("XDG_DATA_DIRS", [AddedSegment "/work/layout/share", InheritedValue])
                    , ("PATH", [AddedSegment (buildDirectory <> "/x/layout-tool/build/layout-tool"), InheritedSegment 0, InheritedSegment 2])
                    ]
            , suiteCabalRemoved = Set.fromList ["DYLD_LIBRARY_PATH", "DYLD_INSERT_LIBRARIES"]
            }

    doctestSuite :: SuiteRecord
    doctestSuite =
        SuiteRecord
            { suiteExecutable = Text.unpack (buildDirectory <> "/t/layout-doctest/build/layout-doctest/layout-doctest")
            , suiteWorkingDirectory = "/work/layout"
            , suiteCabalEnvironment = Map.fromList [("HASKELL_DIST_DIR", relativeBuildDirectory <> "/t/layout-doctest"), ("layout_datadir", "/work/layout/.")]
            , suiteCabalSearchPaths = Map.empty
            , suiteCabalRemoved = Set.empty
            }

    relativeBuildDirectory :: Text
    relativeBuildDirectory = "dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0"

    buildDirectory :: Text
    buildDirectory = "/work/layout/" <> relativeBuildDirectory

-- | A mutant of the arithmetic operator with this span, variant, original text, and replacement text.
mutant :: (Int, Int, Int, Int) -> Text -> Text -> Text -> IO MutantRecord
mutant (startLine, startColumn, endLine, endColumn) variant original replacement = do
    operator <- valid (parseOperatorId "arithmetic-operator")
    site <- valid (sourceSpan startLine startColumn endLine endColumn)
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = variant
            , mutantSpan = site
            , mutantOriginal = original
            , mutantReplacement = replacement
            , mutantDeclarationPath = "layout" :| []
            , mutantOccurrences = 1
            }

valid :: (Show rejection) => Either rejection a -> IO a
valid = either (\rejection -> assertFailure ("a report fixture holds a rejected field: " <> show rejection)) pure
