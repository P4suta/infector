{-# LANGUAGE OverloadedStrings #-}

module GitSelection (gitSelectionTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun)
import Data.ByteString.Char8 qualified as Bytes
import Data.Text qualified as Text
import NativeReport (Mutant (mutantOriginal, mutantReplacement))
import System.Directory (doesDirectoryExist, listDirectory)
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
                let rejectUnknown = do
                        (invalid, _) <- run ["--since", "missing-commit"]
                        assertBool (describeRun invalid) (runExitCode invalid == ExitFailure 64 && Text.isInfixOf "missing-commit" (runStandardError invalid))
                rejectUnknown
                assertEqual "a rejected revision creates no build directory" False =<< doesDirectoryExist (project </> "dist-infector")
                (clean, empty) <- run ["--since", "HEAD"]
                assertEqual (describeRun clean) (ExitSuccess, []) (runExitCode clean, map mutantOriginal empty)
                assertBool (describeRun clean) ("0 mutants selected" `Text.isInfixOf` runStandardError clean)
                original <- Bytes.readFile source
                Bytes.writeFile source (Bytes.unlines [if Bytes.isPrefixOf "eligible age " line then line <> " " else line | line <- Bytes.lines original])
                git ["add", "src/Eligibility.hs"]
                (changed, selected) <- run ["--since=HEAD"]
                assertEqual (describeRun changed) (ExitFailure 1, [(">=", ">"), (">=", "<")]) (runExitCode changed, [(mutantOriginal m, mutantReplacement m) | m <- selected])
                let runs = project </> "dist-infector/infector/runs"
                before <- listDirectory runs
                Bytes.writeFile (project </> "eligibility.cabal") "invalid package\n"
                rejectUnknown
                assertEqual "a rejected revision preserves the previous run" before =<< listDirectory runs
        ]
