{-# LANGUAGE OverloadedStrings #-}

module ProofCampaign (proofCampaignTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun)
import Data.ByteString.Char8 qualified as Bytes
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import FixtureTree (digestTree)
import NativeReport (Mutant (mutantId, mutantRuns, mutantStatus), MutantStatus (Equivalent, Killed))
import System.Directory (createDirectory, doesFileExist)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeDirectory, takeFileName, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, testCase, (@?=))

proofCampaignTests :: TestTree
proofCampaignTests =
    testGroup
        "Boolean campaign"
        [ testCase "replays a proven mutant without starting a failing suite" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                (result, mutants) <- run ["--mutant=664ee28747796908"]
                launched <- doesFileExist counter
                assertEqual (describeRun result) (ExitSuccess, False, [(Equivalent, Map.empty)]) (runExitCode result, launched, [(mutantStatus m, mutantRuns m) | m <- mutants])
                assertBaseline project "not-run"
        , testCase "counts actual baseline and mutant launches for a mixed selection" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "unless (same True && not (same False)) exitFailure"
                (result, mutants) <- run ["--mutate-package=eligibility"]
                assertEqual (describeRun result) ExitSuccess (runExitCode result)
                [mutantId m | m <- mutants, mutantStatus m == Equivalent, Map.null (mutantRuns m)] @?= ["664ee28747796908"]
                let measured = [Text.unpack (mutantId m) | m <- mutants, mutantStatus m == Killed, mutantRuns m == Map.singleton "eligibility:test:ages" Killed]
                length measured @?= 2
                length mutants @?= 3
                launches <- lines <$> readFile counter
                sort launches @?= sort (["baseline", "baseline"] <> measured)
                assertBaseline project "passed"
        , testCase "completes an empty package selection without starting a failing suite" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                Bytes.writeFile (project </> "src/Eligibility.hs") "module Eligibility where\nsame :: a -> a\nsame p = p\n"
                (result, mutants) <- run ["--mutate-package=eligibility"]
                assertEqual (describeRun result) (ExitSuccess, []) (runExitCode result, mutants)
                assertBool (describeRun result) ("0 mutants selected" `Text.isInfixOf` runStandardError result)
                doesFileExist counter >>= (@?= False)
                assertBaseline project "not-run"
        , testCase "rejects an absent replay ID before launching a suite" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                (result, mutants) <- run ["--mutant=0000000000000000"]
                assertEqual (describeRun result) (ExitFailure 64, []) (runExitCode result, mutants)
                assertBool (describeRun result) ("0000000000000000 is absent" `Text.isInfixOf` runStandardError result)
                doesFileExist counter >>= (@?= False)
        , testCase "requires a proof from a suite compiling its own copy of the module" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                let specs = project </> "specs"
                createDirectory specs
                writeFile (specs </> "specs.cabal") $
                    unlines
                        [ "cabal-version: 3.0"
                        , "name: specs"
                        , "version: 1"
                        , "test-suite copy"
                        , "  type: exitcode-stdio-1.0"
                        , "  main-is: Main.hs"
                        , "  hs-source-dirs: ../test ../src"
                        , "  other-modules: Eligibility"
                        , "  build-depends: base"
                        , "  default-language: Haskell2010"
                        ]
                writeFile (project </> "cabal.project") "packages: . specs\nactive-repositories: :none\n"
                writeFile (project </> "cabal.project.local") "package specs\n  ghc-options: -fclear-plugins\n"
                (result, _) <- run ["--mutant=664ee28747796908"]
                outputs <- map takeFileName . Map.keys <$> digestTree [] (project </> "dist-infector/build")
                assertEqual "two compiled copies, one manifest" [2, 1] [length (filter (== name) outputs) | name <- ["Eligibility.hi", "Eligibility.hi.infector.json"]]
                assertEqual (describeRun result) (ExitFailure 3) (runExitCode result)
                launches <- lines <$> readFile counter
                launches @?= ["baseline"]
        ]

assertBaseline :: FilePath -> Bytes.ByteString -> Assertion
assertBaseline project expected = do
    report <- Bytes.readFile (takeDirectory project </> "report.json")
    assertBool (Bytes.unpack report) (("\"baseline\": \"" <> expected <> "\"") `Bytes.isInfixOf` report)

countingSuite :: FilePath -> String -> IO FilePath
countingSuite project assertion = do
    let counter = project </> "suite-launches"
    Bytes.writeFile (project </> "src/Eligibility.hs") "module Eligibility where\nsame :: Bool -> Bool\nsame p = p && p\n"
    writeFile
        (project </> "test/Main.hs")
        ( unlines
            [ "module Main where"
            , "import Control.Monad (unless)"
            , "import Eligibility"
            , "import System.Environment (lookupEnv)"
            , "import System.Exit (exitFailure)"
            , "main :: IO ()"
            , "main = do"
            , "  active <- lookupEnv \"INFECTOR_ACTIVE\""
            , "  appendFile " <> show counter <> " (maybe \"baseline\" id active ++ \"\\n\")"
            , "  " <> assertion
            ]
        )
    pure counter
