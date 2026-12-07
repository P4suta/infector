{-# LANGUAGE OverloadedStrings #-}

module ReportTests (reportTests) where

import Data.Foldable (for_)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Policy.Command (
    Command (Check),
    UsageFailure (MissingCommand, MissingCommitMessageFile, MissingRootFiles, MissingStagedFiles, UnexpectedArguments, UnknownCommand),
    usageText,
 )
import Infector.Policy.Gate (
    Diagnostic (Diagnostic),
    Executable (Executable),
    GateName (GateName),
    Rejection (EmptyCoverage, Findings, MissingTarget, MissingTool),
    Target (Target),
    Verdict (Accepted, Rejected),
 )
import Infector.Policy.Report (
    GateResult (Ran, Skipped),
    Report (Report, reportExitCode, reportStandardError, reportStandardOutput),
    nothingToCheck,
    reportResults,
    reportUsageFailure,
 )
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

reportTests :: TestTree
reportTests = testGroup "report" [resultTests, nothingToCheckTests, usageFailureTests]

resultTests :: TestTree
resultTests =
    testGroup
        "reportResults"
        [ testCase "lists every accepted gate in order and exits 0" $
            reportResults [Ran (GateName "format-haskell") Accepted, Ran (GateName "lint") Accepted]
                @?= Report "format-haskell: accepted\nlint: accepted\n" "" ExitSuccess
        , testCase "names the missing tool of a rejected gate and exits 1" $
            reportResults [Ran (GateName "format-cabal") (Rejected (MissingTool (Executable "cabal-gild")))]
                @?= Report "format-cabal: rejected, missing tool cabal-gild\n" "" (ExitFailure 1)
        , testCase "names the missing target of a rejected gate and exits 1" $
            reportResults [Ran (GateName "lint") (Rejected (MissingTarget (Target "policy/src")))]
                @?= Report "lint: rejected, missing target policy/src\n" "" (ExitFailure 1)
        , testCase "reports empty coverage of a rejected gate and exits 1" $
            reportResults [Ran (GateName "core-purity") (Rejected EmptyCoverage)]
                @?= Report "core-purity: rejected, no covered file\n" "" (ExitFailure 1)
        , testCase "indents each nonblank line of the tool's diagnostic below the rejected gate and exits 1" $
            reportResults [Ran (GateName "lint") (Rejected (Findings (Diagnostic lintDiagnostic)))]
                @?= Report
                    ( Text.unlines
                        [ "lint: rejected"
                        , "  policy/src/Wordlist.hs:3:9: Warning: Use concatMap"
                        , "  Found:"
                        , "    concat (map expand entries)"
                        , ""
                        , "  1 hint"
                        ]
                    )
                    ""
                    (ExitFailure 1)
        , testCase "keeps the order and every diagnostic of several rejected gates" $
            reportResults
                [ Ran (GateName "format-haskell") (Rejected (Findings (Diagnostic "policy/src/Scoreboard.hs\n")))
                , Ran (GateName "format-cabal") Accepted
                , Ran (GateName "lint") (Rejected (Findings (Diagnostic unterminatedDiagnostic)))
                , Ran (GateName "warnings") (Rejected (MissingTool (Executable "cabal")))
                ]
                @?= Report
                    ( Text.unlines
                        [ "format-haskell: rejected"
                        , "  policy/src/Scoreboard.hs"
                        , "format-cabal: accepted"
                        , "lint: rejected"
                        , "  policy/src/Wordlist.hs:3:9: Warning: Use concatMap"
                        , "  policy/test/Tally.hs:7:1: Warning: Use concatMap"
                        , "warnings: rejected, missing tool cabal"
                        ]
                    )
                    ""
                    (ExitFailure 1)
        , testCase "marks a skipped gate and exits 0 when every gate that ran accepts" $
            reportResults [Ran (GateName "format-haskell") Accepted, Skipped (GateName "format-cabal")]
                @?= Report "format-haskell: accepted\nformat-cabal: skipped, no covered file\n" "" ExitSuccess
        ]

-- | A report in HLint's layout, with a blank line before its summary.
lintDiagnostic :: Text
lintDiagnostic = "policy/src/Wordlist.hs:3:9: Warning: Use concatMap\nFound:\n  concat (map expand entries)\n\n1 hint\n"

-- | Tool output whose last line has no line break.
unterminatedDiagnostic :: Text
unterminatedDiagnostic = "policy/src/Wordlist.hs:3:9: Warning: Use concatMap\npolicy/test/Tally.hs:7:1: Warning: Use concatMap"

nothingToCheckTests :: TestTree
nothingToCheckTests =
    testGroup
        "nothingToCheck"
        [ testCase "says that nothing remains to check and exits 0" $ do
            reportExitCode nothingToCheck @?= ExitSuccess
            reportStandardError nothingToCheck @?= ""
            assertContains "standard output" ["nothing to check"] (Text.toLower (reportStandardOutput nothingToCheck))
        ]

usageFailureTests :: TestTree
usageFailureTests =
    testGroup
        "reportUsageFailure"
        [ testCase "refuses a missing command with the usage text" $
            assertUsageFailure [] MissingCommand
        , testCase "names an unknown command" $
            assertUsageFailure ["verify"] (UnknownCommand "verify")
        , testCase "names the command and every unexpected argument" $
            assertUsageFailure ["check", "policy/src", "policy/test"] (UnexpectedArguments Check ("policy/src" :| ["policy/test"]))
        , testCase "refuses staged without a file" $
            assertUsageFailure ["staged"] MissingStagedFiles
        , testCase "refuses commit-message without a file" $
            assertUsageFailure ["commit-message"] MissingCommitMessageFile
        , testCase "names every missing root file" $
            assertUsageFailure
                ["cabal.project", "policy/infector-policy.cabal"]
                (MissingRootFiles ("cabal.project" :| ["policy/infector-policy.cabal"]))
        , testCase "explains each kind of usage failure differently" $ do
            let explanations = map (reportStandardError . reportUsageFailure) everyKindOfUsageFailure
            assertBool ("two usage failures share an explanation: " <> show explanations) (nub explanations == explanations)
        , testCase "names every command in the usage text" $
            assertContains "the usage text" ["check", "check-packages", "staged", "format", "commit-message", "test", "e2e", "advisories"] usageText
        ]

everyKindOfUsageFailure :: [UsageFailure]
everyKindOfUsageFailure =
    [ MissingCommand
    , UnknownCommand "verify"
    , UnexpectedArguments Check ("policy/src" :| [])
    , MissingStagedFiles
    , MissingCommitMessageFile
    , MissingRootFiles ("cabal.project" :| [])
    ]

-- | Asserts exit status 64, nothing on standard output, and every fragment and the usage text on standard error.
assertUsageFailure :: [Text] -> UsageFailure -> Assertion
assertUsageFailure fragments failure = do
    let report = reportUsageFailure failure
    reportExitCode report @?= ExitFailure 64
    reportStandardOutput report @?= ""
    assertContains "standard error" (fragments <> [usageText]) (reportStandardError report)

assertContains :: String -> [Text] -> Text -> Assertion
assertContains place fragments text =
    for_ fragments $ \fragment ->
        assertBool
            (place <> " does not contain " <> show fragment <> ":\n" <> Text.unpack text)
            (fragment `Text.isInfixOf` text)
