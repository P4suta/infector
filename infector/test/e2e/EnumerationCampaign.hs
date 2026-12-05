{-# LANGUAGE OverloadedStrings #-}

module EnumerationCampaign (enumerationTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode), describeRun, runCaptured)
import Data.Text qualified as Text
import NativeReport (Mutant (mutantId, mutantOperator, mutantOriginal, mutantReplacement, mutantStatus), MutantStatus (Killed, Survived))
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

enumerationTests :: TestTree
enumerationTests =
    testGroup
        "enumeration constructors"
        [ testCase ("matches source edits and detects a missing branch assertion at -O" <> level) $
            withEligibility $ \project run -> do
                let source = project </> "src/Eligibility.hs"
                    suite = project </> "test/Main.hs"
                    writeLibrary north south =
                        writeFile source . unlines $
                            [ "module Eligibility where"
                            , "data Direction = North | South deriving Eq"
                            , "opposite North = " <> north
                            , "opposite South = " <> south
                            , "data Payload = Empty | Filled Int"
                            , "payload = Empty"
                            , "data Shade = Light | Medium | Dark"
                            , "shade = Light"
                            , "data Single = Only"
                            , "single = Only"
                            ]
                    writeSuite assertion =
                        writeFile suite . unlines $
                            ["module Main where", "import Eligibility", "import System.Exit (exitFailure)", "main = if " <> assertion <> " then pure () else exitFailure"]
                    original = writeLibrary "South" "Eligibility.North"
                    select :: [String]
                    select = ["--mutate-package", "eligibility"]
                env <- getEnvironment
                let ordinary expected = do
                        result <- runCaptured project "cabal" ["test", "ages"] env
                        assertEqual (describeRun result) expected (runExitCode result)
                appendFile (project </> "cabal.project") ("optimization: " <> level <> "\n")
                original
                writeSuite "opposite South `seq` opposite North == South"
                ordinary ExitSuccess
                (weak, mutations) <- run select
                assertEqual (describeRun weak) [("South", "North", Killed), ("Eligibility.North", "Eligibility.South", Survived)] [(mutantOriginal m, mutantReplacement m, mutantStatus m) | m <- mutations]
                survivor <- case [mutantId m | m <- mutations, mutantStatus m == Survived, mutantOperator m == "enumeration-constructor"] of
                    [identifier] -> pure identifier
                    _ -> assertFailure (describeRun weak)
                writeLibrary "North" "Eligibility.North"
                ordinary (ExitFailure 1)
                writeLibrary "South" "Eligibility.South"
                ordinary ExitSuccess
                writeSuite "opposite North == South && opposite South == North"
                ordinary (ExitFailure 1)
                original
                ordinary ExitSuccess
                (strong, replay) <- run (select <> ["--mutant", Text.unpack survivor])
                assertEqual (describeRun strong) (ExitSuccess, [(survivor, Killed)]) (runExitCode strong, [(mutantId m, mutantStatus m) | m <- replay])
        | level <- ["0", "1"]
        ]
