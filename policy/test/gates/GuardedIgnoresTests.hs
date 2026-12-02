{-# LANGUAGE OverloadedStrings #-}

-- | The closed list of ignored advisories and the decisions that hold both configurations to it, beyond the fixtures of the gate.
module GuardedIgnoresTests (guardedIgnoresTests) where

import Data.ByteString (ByteString)
import Data.Text qualified as Text
import Infector.Policy.GuardedIgnores (
    GuardRule (RestrictedFunction, RestrictedModule),
    GuardedIgnore (GuardedIgnore),
    guardedAdvisories,
    ignoreConfigurationFindings,
    lintConfigurationFindings,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

guardedIgnoresTests :: TestTree
guardedIgnoresTests =
    testGroup
        "guarded ignores"
        [ testCase "holds HSEC-2023-0007 alone, guarded by readFloat, the parsers of the classes Read, Read1, and Read2, and the lexer of Read" $
            guardedAdvisories
                @?= [ GuardedIgnore
                        "HSEC-2023-0007"
                        ( map
                            RestrictedFunction
                            ["numberToRational", "read", "readEither", "readFloat", "readIO", "readList", "readListDefault", "readListPrec", "readListPrecDefault", "readLn", "readMaybe", "readPrec", "readPrec1", "readPrec2", "readSigned", "reads", "readsBinary1", "readsPrec", "readsPrec1", "readsPrec2", "readsUnary", "readsUnary1"]
                            <> [RestrictedModule "Text.Read.Lex"]
                        )
                    ]
        , testCase "accepts an ignore configuration with exactly the listed entries, each with a reason" $
            ignoreConfigurationFindings guardedAdvisories "# A comment.\n\n[[IgnoredVulns]]\nid = \"HSEC-2023-0007\"\nreason = \"guarded by the lint gate\"\n"
                @?= []
        , testCase "names the line of a form that the decision doesn't read, such as a date without quotes" $ do
            let findings = ignoreConfigurationFindings guardedAdvisories "[[IgnoredVulns]]\nid = \"HSEC-2023-0007\"\nreason = \"guarded by the lint gate\"\nignoreUntil = 2027-01-01\n"
            assertBool ("expected a finding that names line 4, got " <> show findings) (any ("line 4" `Text.isInfixOf`) findings)
        , testCase "decides with the list that it receives, so a further advisory needs its own entry and its own restriction" $ do
            let further = guardedAdvisories <> [GuardedIgnore "HSEC-2099-0001" [RestrictedFunction "unsafeCoerce"]]
                ignores :: ByteString
                ignores = "[[IgnoredVulns]]\nid = \"HSEC-2023-0007\"\nreason = \"guarded by the lint gate\"\n"
                restrictions :: ByteString
                restrictions = "- functions:\n    - name: [numberToRational, read, readEither, readFloat, readIO, readList, readListDefault, readListPrec, readListPrecDefault, readLn, readMaybe, readPrec, readPrec1, readPrec2, readSigned, reads, readsBinary1, readsPrec, readsPrec1, readsPrec2, readsUnary, readsUnary1]\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n"
            (lintConfigurationFindings guardedAdvisories restrictions, ignoreConfigurationFindings guardedAdvisories ignores) @?= ([], [])
            assertBool "expected a finding of the missing entry that names HSEC-2099-0001" (any ("HSEC-2099-0001" `Text.isInfixOf`) (ignoreConfigurationFindings further ignores))
            assertBool
                "expected a finding of the missing restriction that names HSEC-2099-0001 and unsafeCoerce"
                (any (\finding -> all (`Text.isInfixOf` finding) ["HSEC-2099-0001", "unsafeCoerce"]) (lintConfigurationFindings further restrictions))
        ]
