module CommandTests (commandTests) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Infector.Policy.Command (
    Command (Check, Format, Staged),
    UsageFailure (MissingCommand, MissingStagedFiles, UnexpectedArguments, UnknownCommand),
    parseCommand,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

commandTests :: TestTree
commandTests =
    testGroup
        "parseCommand"
        [ testCase "reads check" $
            parseCommand ["check"] @?= Right Check
        , testCase "reads format" $
            parseCommand ["format"] @?= Right Format
        , testCase "reads staged with every file in order, leaving exempt and absent files to the plan" $
            parseCommand ["staged", gateSource, lintFixture, removedSource]
                @?= Right (Staged (gateSource :| [lintFixture, removedSource]))
        , testCase "refuses an empty command line as a missing command" $
            parseCommand [] @?= Left MissingCommand
        , testCase "refuses an unknown command and names it" $
            parseCommand ["verify"] @?= Left (UnknownCommand "verify")
        , testCase "matches command names exactly" $
            parseCommand ["Check"] @?= Left (UnknownCommand "Check")
        , testCase "refuses staged without a file" $
            parseCommand ["staged"] @?= Left MissingStagedFiles
        , testCase "refuses an argument after check" $
            parseCommand ["check", "policy/src"] @?= Left (UnexpectedArguments Check ("policy/src" :| []))
        , testCase "refuses arguments after format and names all of them" $
            parseCommand ["format", "policy/src", "policy/test"]
                @?= Left (UnexpectedArguments Format ("policy/src" :| ["policy/test"]))
        ]

gateSource :: FilePath
gateSource = "policy/src/Infector/Policy/Gate.hs"

lintFixture :: FilePath
lintFixture = "policy/fixtures/lint/rejected/concat-of-map/Wordlist.hs"

removedSource :: FilePath
removedSource = "policy/src/Infector/Policy/Removed.hs"
