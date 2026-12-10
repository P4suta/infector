module CommandTests (commandTests) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Infector.Policy.Command (
    Command (Advisories, Check, CheckPackages, CommitMessage, EndToEnd, Format, ReleaseAssets, Staged, Test),
    UsageFailure (MissingAssetDirectory, MissingCommand, MissingCommitMessageFile, MissingStagedFiles, UnexpectedArguments, UnknownCommand),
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
        , testCase "reads check-packages and refuses a path after it" $
            map parseCommand [["check-packages"], ["check-packages", "infector"]]
                @?= [Right CheckPackages, Left (UnexpectedArguments CheckPackages ("infector" :| []))]
        , testCase "reads format" $
            parseCommand ["format"] @?= Right Format
        , testCase "reads advisories, and refuses an argument after it" $
            map parseCommand [["advisories"], ["advisories", "cabal.project.freeze"]]
                @?= [Right Advisories, Left (UnexpectedArguments Advisories ("cabal.project.freeze" :| []))]
        , testCase "reads release-assets with its output directory, and refuses none and a second one" $
            map parseCommand [["release-assets", "dist/release"], ["release-assets"], ["release-assets", "dist/release", "dist/other"]]
                @?= [Right (ReleaseAssets "dist/release"), Left MissingAssetDirectory, Left (UnexpectedArguments (ReleaseAssets "dist/release") ("dist/other" :| []))]
        , testCase "reads test and e2e" $
            map (\word -> parseCommand [word]) ["test", "e2e"] @?= [Right Test, Right EndToEnd]
        , testCase "refuses an argument after test and after e2e" $
            map (\word -> parseCommand [word, "infector:test:infector-test"]) ["test", "e2e"]
                @?= [Left (UnexpectedArguments command ("infector:test:infector-test" :| [])) | command <- [Test, EndToEnd]]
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
        , testCase "reads commit-message with the message file that git passes to its hook" $
            parseCommand ["commit-message", commitMessageFile]
                @?= Right (CommitMessage commitMessageFile)
        , testCase "refuses commit-message without a file" $
            parseCommand ["commit-message"] @?= Left MissingCommitMessageFile
        , testCase "refuses a second file after commit-message and names it" $
            parseCommand ["commit-message", commitMessageFile, "notes.txt"]
                @?= Left (UnexpectedArguments (CommitMessage commitMessageFile) ("notes.txt" :| []))
        ]

commitMessageFile :: FilePath
commitMessageFile = ".git/COMMIT_EDITMSG"

gateSource :: FilePath
gateSource = "policy/src/Infector/Policy/Gate.hs"

lintFixture :: FilePath
lintFixture = "policy/fixtures/lint/rejected/concat-of-map/Wordlist.hs"

removedSource :: FilePath
removedSource = "policy/src/Infector/Policy/Removed.hs"
