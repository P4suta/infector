{-# LANGUAGE OverloadedStrings #-}

-- | A check that decides about a file's bytes in the developer command itself, run through a gate that refuses files holding a marker.
module FileDecisionTests (fileDecisionTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Text qualified as Text
import Harness (assertFindings, locateEnvironment, withScratch)
import Infector.Policy.Gate (
    Check (DecideFile),
    Diagnostic (Diagnostic),
    Environment (repositoryRoot),
    Gate (Gate, gateChecks, gateCovers, gateDefaultTargets, gateName, gateRepairInvocations, gateScope),
    GateName (GateName),
    Rejection (Findings, MissingTarget),
    Scope (ReceivedFiles),
    Target (Target),
    Verdict (Accepted, Rejected),
 )
import Infector.Policy.Run (runGate)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

fileDecisionTests :: TestTree
fileDecisionTests =
    testGroup
        "file decisions"
        [ testCase "refuses a file at a path relative to the repository root whose bytes the decision refuses, and names the path" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            ByteString.writeFile (scratch </> "marked.txt") "line\nREFUSE\n"
            verdict <- runGate environment{repositoryRoot = scratch} markerGate [Target "marked.txt"]
            assertFindings ["marked.txt", markerDiagnostic] verdict
        , testCase "refuses a file at an absolute path whose bytes the decision refuses, and names the path" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            let marked = scratch </> "notes" </> "marked.txt"
            createDirectoryIfMissing True (scratch </> "notes")
            ByteString.writeFile marked "REFUSE\n"
            verdict <- runGate environment markerGate [Target marked]
            assertFindings [Text.pack marked, markerDiagnostic] verdict
        , testCase "accepts a file whose bytes the decision accepts" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            ByteString.writeFile (scratch </> "plain.txt") "accept\n"
            verdict <- runGate environment{repositoryRoot = scratch} markerGate [Target "plain.txt"]
            verdict @?= Accepted
        , testCase "keeps the findings of every refused file and names no accepted one" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            ByteString.writeFile (scratch </> "first.txt") "REFUSE\n"
            ByteString.writeFile (scratch </> "plain.txt") "accept\n"
            ByteString.writeFile (scratch </> "second.txt") "REFUSE\n"
            verdict <- runGate environment{repositoryRoot = scratch} markerGate (map Target ["first.txt", "plain.txt", "second.txt"])
            assertFindings ["first.txt", "second.txt"] verdict
            case verdict of
                Rejected (Findings (Diagnostic text)) -> assertBool ("the findings name the accepted file: " <> show verdict) (not ("plain.txt" `Text.isInfixOf` text))
                _ -> pure ()
        , testCase "rejects a target that does not exist before deciding about any file" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            ByteString.writeFile (scratch </> "marked.txt") "REFUSE\n"
            verdict <- runGate environment{repositoryRoot = scratch} markerGate [Target "absent.txt", Target "marked.txt"]
            verdict @?= Rejected (MissingTarget (Target "absent.txt"))
        ]

-- | A gate that checks every file it receives and refuses one that holds the marker @REFUSE@.
markerGate :: Gate
markerGate =
    Gate
        { gateName = GateName "marker"
        , gateDefaultTargets = []
        , gateScope = ReceivedFiles
        , gateCovers = const (const True)
        , gateChecks = \_ files -> [DecideFile file refuseMarker | file <- toList files]
        , gateRepairInvocations = Nothing
        }

refuseMarker :: ByteString -> Maybe Diagnostic
refuseMarker bytes
    | "REFUSE" `ByteString.isInfixOf` bytes = Just (Diagnostic markerDiagnostic)
    | otherwise = Nothing

markerDiagnostic :: Text
markerDiagnostic = "holds the marker"
