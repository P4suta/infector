{-# LANGUAGE OverloadedStrings #-}

{- | The rule for commit messages on a table of accepted and refused messages, each refused one with every defect in the order of the rules.
The gate that applies the rule to a message file follows.
-}
module CommitMessageTests (commitMessageTests) where

import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Harness (assertFindings, locateEnvironment, withScratch)
import Infector.Policy.CommitMessage (
    CommitMessageDefect (
        EmptyDescription,
        EmptySubject,
        InvalidScope,
        MissingSeparator,
        SecondLineNotEmpty,
        SubjectTooLong,
        UnknownType
    ),
    commitMessageDefects,
 )
import Infector.Policy.Gate (
    Diagnostic (Diagnostic),
    Environment,
    Rejection (Findings, MissingTarget),
    Target (Target),
    Verdict (Accepted, Rejected),
 )
import Infector.Policy.Gates (commitMessage)
import Infector.Policy.Run (runGate)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

commitMessageTests :: TestTree
commitMessageTests =
    testGroup
        "commit messages"
        [ testGroup
            "commitMessageDefects"
            [ testGroup "accepted" (map accepted acceptedMessages <> acceptedLengths <> [everyType])
            , testGroup "refused" (map refused refusedMessages <> refusedLengths)
            ]
        , gateTests
        ]

-- | The gate that applies the rule to a message file, as the command for commit messages runs it.
gateTests :: TestTree
gateTests =
    testGroup
        "commit-message gate"
        [ testCase "refuses a message file whose subject is too long, and names the file and the number of code points" . withMessage ("docs: " <> Text.replicate 67 "a" <> "\n") $
            \environment message -> runGate environment commitMessage [Target message] >>= assertFindings [Text.pack message, "73"]
        , testCase "refuses a message file with an unknown type, and names the type" . withMessage "feature: repair the gate\n" $
            \environment message -> runGate environment commitMessage [Target message] >>= assertFindings [Text.pack message, "feature"]
        , testCase "names each defect of a message on a line of its own" . withMessage ("Feature(Gate):" <> Text.replicate 60 "x" <> "\nThe body follows without an empty line.\n") $
            \environment message -> do
                verdict <- runGate environment commitMessage [Target message]
                assertFindings [Text.pack message, "74", "Feature", "(Gate)"] verdict
                case verdict of
                    Rejected (Findings (Diagnostic text)) -> length (Text.lines text) @?= 5
                    _ -> pure ()
        , testCase "accepts a message file that passes every rule" . withMessage "fix: repair the gate\n\nThe body explains the change.\n" $
            \environment message -> runGate environment commitMessage [Target message] >>= (@?= Accepted)
        , testCase "rejects a message file that doesn't exist as a missing target" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            let absent = scratch </> "COMMIT_EDITMSG"
            verdict <- runGate environment commitMessage [Target absent]
            verdict @?= Rejected (MissingTarget (Target absent))
        ]

-- | Runs a test with a message file of this content in a fresh directory, given the environment of this checkout and the file's absolute path.
withMessage :: Text -> (Environment -> FilePath -> Assertion) -> Assertion
withMessage content test = withScratch $ \scratch -> do
    environment <- locateEnvironment
    let message = scratch </> "COMMIT_EDITMSG"
    ByteString.writeFile message (encodeUtf8 content)
    test environment message

acceptedMessages :: [(String, Text)]
acceptedMessages =
    [ ("a subject with a type", "build: check the sources of the tool's library\n")
    , ("a subject with a scope and a body after an empty line", "test(infector): pin how the reader refuses values\n\nThe body explains the change.\n")
    , ("a subject with a scope and the mark of a breaking change", "feat(api)!: drop the flag that the old reader needed\n")
    , ("a scope of lowercase letters, digits, and hyphens", "fix(ghc-9-14): accept the new syntax tree\n")
    , ("a colon in the description", "fix: refuse a: b\n")
    , ("a subject without a final line feed", "fix: repair the gate")
    , ("comment lines before and after the subject", "# Please enter the commit message for your changes.\nfix: repair the gate\n# On branch main\n")
    , ("a line after git's scissors line that would otherwise be the second line", "fix: repair the gate\n" <> scissors <> "\nthis line follows the scissors line\n")
    , ("a long diff after git's scissors line", "fix: repair the gate\n\n" <> scissors <> "\ndiff --git a/policy b/policy\n+" <> Text.replicate 200 "x" <> "\n")
    ]

refusedMessages :: [(String, Text, [CommitMessageDefect])]
refusedMessages =
    [ ("an empty message", "", [EmptySubject])
    , ("a message of comment lines alone", "# Please enter the commit message for your changes.\n", [EmptySubject])
    , ("an empty first line before the subject", "\nfix: repair the gate\n", [EmptySubject, SecondLineNotEmpty])
    , ("a type that the repository doesn't use", "feature: repair the gate\n", [UnknownType "feature"])
    , ("a type with an uppercase letter", "Fix: repair the gate\n", [UnknownType "Fix"])
    , ("a subject without a type and a colon", "add the reader\n", [UnknownType "add the reader", MissingSeparator])
    , ("a scope with an uppercase letter", "fix(Gate): repair the gate\n", [InvalidScope "(Gate)"])
    , ("an empty scope", "fix(): repair the gate\n", [InvalidScope "()"])
    , ("a scope without its closing parenthesis", "fix(gate: repair the gate\n", [InvalidScope "(gate"])
    , ("the mark of a breaking change before the scope", "fix!(gate): repair the gate\n", [InvalidScope "!(gate)"])
    , ("a colon without a space", "fix:repair the gate\n", [MissingSeparator])
    , ("a colon with two spaces", "fix:  repair the gate\n", [MissingSeparator])
    , ("an empty description after a colon and a space", "fix: \n", [EmptyDescription])
    , ("a colon at the end of the subject", "fix:\n", [MissingSeparator, EmptyDescription])
    , ("a body right after the subject", "fix: repair the gate\nThe body explains the change.\n", [SecondLineNotEmpty])
    , ("a body after a comment line that follows the subject", "fix: repair the gate\n# On branch main\nThe body explains the change.\n", [SecondLineNotEmpty])
    , ("a second line that holds a space", "fix: repair the gate\n \n", [SecondLineNotEmpty])
    ]

-- | The subjects at the limit of 72 code points and one beyond, built by repetition, with their counts checked before the rule.
acceptedLengths :: [TestTree]
acceptedLengths =
    [ withLength "accepts a subject of 72 ASCII code points" 72 72 ("docs: " <> Text.replicate 66 "a") []
    , withLength "accepts a subject of 72 code points beyond ASCII, which UTF-8 writes in 138 bytes" 72 138 ("docs: " <> Text.replicate 66 "\x00E9") []
    , withLength "accepts a subject of 72 code points beyond the Basic Multilingual Plane, which UTF-8 writes in 270 bytes" 72 270 ("docs: " <> Text.replicate 66 "\x1F600") []
    ]

refusedLengths :: [TestTree]
refusedLengths =
    [ withLength "refuses a subject of 73 ASCII code points" 73 73 ("docs: " <> Text.replicate 67 "a") [SubjectTooLong 73]
    , withLength "refuses a subject of 73 code points beyond ASCII" 73 140 ("docs: " <> Text.replicate 67 "\x00E9") [SubjectTooLong 73]
    , withLength "refuses a subject of 73 code points beyond the Basic Multilingual Plane" 73 274 ("docs: " <> Text.replicate 67 "\x1F600") [SubjectTooLong 73]
    , withLength
        "lists every defect of a subject that breaks several rules, in the order of the rules"
        74
        74
        ("Feature(Gate):" <> Text.replicate 60 "x")
        [SubjectTooLong 74, UnknownType "Feature", InvalidScope "(Gate)", MissingSeparator, SecondLineNotEmpty]
    ]

-- | A test of a subject with this many code points and UTF-8 bytes, followed by a body line right after it when it expects 'SecondLineNotEmpty'.
withLength :: String -> Int -> Int -> Text -> [CommitMessageDefect] -> TestTree
withLength description codePoints bytes subject expected =
    testCase description $ do
        assertBool ("the subject has " <> show (Text.length subject) <> " code points") (Text.length subject == codePoints)
        assertBool ("the subject has " <> show (ByteString.length (encodeUtf8 subject)) <> " bytes") (ByteString.length (encodeUtf8 subject) == bytes)
        commitMessageDefects (subject <> body) @?= expected
  where
    body :: Text
    body = if SecondLineNotEmpty `elem` expected then "\nThe body follows without an empty line.\n" else "\n"

everyType :: TestTree
everyType =
    testCase "accepts every type that the repository uses" $
        [(commitType, commitMessageDefects (commitType <> ": change the repository\n")) | commitType <- types]
            @?= [(commitType, []) | commitType <- types]
  where
    types :: [Text]
    types = ["build", "chore", "ci", "docs", "feat", "fix", "perf", "refactor", "revert", "style", "test"]

accepted :: (String, Text) -> TestTree
accepted (description, message) = testCase ("accepts " <> description) (commitMessageDefects message @?= [])

refused :: (String, Text, [CommitMessageDefect]) -> TestTree
refused (description, message, expected) = testCase ("refuses " <> description) (commitMessageDefects message @?= expected)

-- | The scissors line that @git commit --verbose@ writes before the diff, as the documentation of @git commit --cleanup=scissors@ gives it.
scissors :: Text
scissors = "# ------------------------ >8 ------------------------"
