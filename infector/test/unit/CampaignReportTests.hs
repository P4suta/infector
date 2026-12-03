{-# LANGUAGE OverloadedStrings #-}

{- | The native report of a campaign from its suites and the statuses of its mutants.
Reports compare by their encodings, since a report has no 'Eq' instance.
-}
module CampaignReportTests (campaignReportTests) where

import CompositionExamples (composedOf)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Infector.Core.Campaign (campaignReport)
import Infector.Core.EnvironmentChange (SearchPathItem (AddedSegment, InheritedValue), VariableChange (Removed, SetTo))
import Infector.Core.Report (Report (Report), ReportedMutant (ReportedMutant), SuiteRecord (SuiteRecord), encodeReport)
import Infector.Core.Result (MutantStatus (Killed, Survived))
import Infector.Core.SuiteRun (SuiteSetup (SuiteSetup))
import Infector.Protocol.Manifest (MutantRecord (MutantRecord))
import Infector.Protocol.MutantIdentity (SourcePath, parseOperatorId, parseSourcePath, sourceSpan)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

campaignReportTests :: TestTree
campaignReportTests =
    testGroup
        "campaign report"
        [ testCase "records each suite's executable, working directory, and changes, and each file's mutants with their statuses" $ do
            layout <- sourcePath "src/Layout.hs"
            other <- sourcePath "src/Other.hs"
            first <- record 3
            second <- record 7
            let changes :: Map Text VariableChange
                changes = Map.fromList [("HASKELL_DIST_DIR", SetTo "/work/layout/dist"), ("OLD", Removed), ("PATH", composedOf (AddedSegment "/work/layout/bin" :| [InheritedValue]))]
                setups :: Map Text SuiteSetup
                setups =
                    Map.fromList
                        [ ("layout:test:layout-test", SuiteSetup "/work/layout/layout-test" ["--hide-successes"] "/work/layout" (Map.fromList [("API_TOKEN", "secret"), ("PATH", "/work/layout/bin:/work/bin")]) changes)
                        , ("layout:test:doctests", SuiteSetup "/work/layout/doctests" [] "/work/layout/docs" (Map.singleton "HOME" "/work/home") Map.empty)
                        ]
                expected :: Report
                expected =
                    Report
                        ( Map.fromList
                            [ ("layout:test:layout-test", SuiteRecord "/work/layout/layout-test" "/work/layout" changes)
                            , ("layout:test:doctests", SuiteRecord "/work/layout/doctests" "/work/layout/docs" Map.empty)
                            ]
                        )
                        (Map.fromList [(layout, [ReportedMutant first Killed, ReportedMutant second Survived]), (other, [])])
            encodeReport (campaignReport setups (Map.fromList [(layout, [(second, Survived), (first, Killed)]), (other, [])])) @?= encodeReport expected
        , testCase "reports a campaign without suites and files as the empty report" $
            encodeReport (campaignReport Map.empty Map.empty) @?= encodeReport (Report Map.empty Map.empty)
        ]

-- | A mutant of the operator @+@ on this line.
record :: Int -> IO MutantRecord
record line = do
    operator <- either (assertFailure . show) pure (parseOperatorId "arithmetic-operator")
    siteSpan <- either (assertFailure . show) pure (sourceSpan line 5 line 6)
    pure (MutantRecord operator "plus-to-minus" siteSpan "+" "-" ("layout" :| []) 1 Nothing)

sourcePath :: Text -> IO SourcePath
sourcePath path = either (\rejection -> assertFailure ("expected a source path, but got " <> show rejection)) pure (parseSourcePath path)
