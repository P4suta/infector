{-# LANGUAGE OverloadedStrings #-}

-- | The closed list of ignored advisories and the decision that holds the HLint configuration to it, beyond the fixtures of the gate.
module GuardedIgnoresTests (guardedIgnoresTests) where

import Data.ByteString (ByteString)
import Data.Text qualified as Text
import Infector.Policy.GuardedIgnores (
    GuardRule (RestrictedFunction, RestrictedModule),
    GuardedIgnore (GuardedIgnore),
    guardedAdvisories,
    lintConfigurationFindings,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

guardedIgnoresTests :: TestTree
guardedIgnoresTests =
    testGroup
        "guarded ignores"
        [ testCase "holds HSEC-2023-0007 on base alone, with a reason and the restrictions of the two functions that it names and their lexer" $
            guardedAdvisories
                @?= [ GuardedIgnore
                        "HSEC-2023-0007"
                        "base"
                        "base has no fixed release, and the lint gate refuses the functions that the advisory names"
                        [RestrictedFunction "numberToRational", RestrictedFunction "readFloat", RestrictedModule "Text.Read.Lex"]
                    ]
        , testCase "decides with the list that it receives, so a further ignore needs its own restriction" $ do
            let further = guardedAdvisories <> [GuardedIgnore "HSEC-2099-0001" "toml-reader" "a reason" [RestrictedFunction "unsafeCoerce"]]
                restrictions :: ByteString
                restrictions = "- functions:\n    - name: [numberToRational, readFloat]\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n"
            lintConfigurationFindings guardedAdvisories restrictions @?= []
            assertBool
                "expected a finding of the missing restriction that names HSEC-2099-0001 and unsafeCoerce"
                (any (\finding -> all (`Text.isInfixOf` finding) ["HSEC-2099-0001", "unsafeCoerce"]) (lintConfigurationFindings further restrictions))
        ]
