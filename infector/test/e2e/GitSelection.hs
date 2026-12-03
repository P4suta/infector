{-# LANGUAGE OverloadedStrings #-}

module GitSelection (gitSelectionTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun)
import Data.ByteString.Char8 qualified as Bytes
import Data.Text qualified as Text
import NativeReport (Mutant (mutantOriginal))
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import System.Process (callProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

gitSelectionTests :: TestTree
gitSelectionTests =
    testGroup
        "Git line selection"
        [ testCase "selects working tree lines changed since a commit" $
            withEligibility $ \project run -> do
                let source = project </> "src/Eligibility.hs"
                    git args = callProcess "git" (["-C", project, "-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid", "-c", "commit.gpgSign=false", "-c", "core.hooksPath=/dev/null"] <> args)
                Bytes.appendFile source "\nextra :: Int -> Int\nextra n = n + 1\n"
                git ["init", "--quiet"]
                git ["add", "."]
                git ["commit", "--quiet", "-m", "Fixture"]
                (clean, empty) <- run ["--since", "HEAD"]
                assertEqual (describeRun clean) (ExitSuccess, []) (runExitCode clean, map mutantOriginal empty)
                original <- Bytes.readFile source
                Bytes.writeFile source (Bytes.unlines [if Bytes.isPrefixOf "eligible age " line then line <> " " else line | line <- Bytes.lines original])
                git ["add", "src/Eligibility.hs"]
                (changed, selected) <- run ["--since=HEAD"]
                assertEqual (describeRun changed) (ExitFailure 1, [">="]) (runExitCode changed, map mutantOriginal selected)
                (invalid, _) <- run ["--since", "missing-commit"]
                assertBool (describeRun invalid) (runExitCode invalid == ExitFailure 64 && Text.isInfixOf "missing-commit" (runStandardError invalid))
        ]
