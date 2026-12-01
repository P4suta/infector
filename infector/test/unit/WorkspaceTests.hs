{-# LANGUAGE OverloadedStrings #-}

-- | The paths of a campaign's workspace below a synthetic project root.
module WorkspaceTests (workspaceTests) where

import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, PropertyT, cover, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.Workspace (
    BaselineOutputPaths (BaselineOutputPaths),
    MutantRunPaths (MutantRunPaths),
    baselineOutputPaths,
    baselineTraceDirectory,
    buildDirectory,
    captureDirectory,
    earlierRuns,
    gitignoreContent,
    gitignorePath,
    isManifestFile,
    manifestDirectory,
    mutantRunPaths,
    numberedSuites,
    planPath,
    runDirectory,
    runsDirectory,
    sessionFilePath,
 )
import Infector.Protocol.Digest (parseDigest, renderDigest)
import Infector.Protocol.MutantIdentity (parseMutantId)
import Infector.Protocol.Session (sessionDigest, sessionFileName)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

workspaceTests :: TestTree
workspaceTests =
    testGroup
        "workspace"
        [ testCase "places the build directory, its .gitignore, the plan, and the manifests' directory below the root" $
            (buildDirectory root, gitignorePath root, planPath root, manifestDirectory root)
                @?= ("/work/layout/dist-infector", "/work/layout/dist-infector/.gitignore", "/work/layout/dist-infector/cache/plan.json", "/work/layout/dist-infector/build")
        , testCase "writes * and a line feed into the .gitignore" $
            gitignoreContent @?= "*\n"
        , testCase "takes a file whose name ends in .infector.json as a manifest" $
            [(name, isManifestFile name) | (name, _) <- manifestNames] @?= manifestNames
        , testCase "places the session file below sessions with the name of its digest" $ do
            let digest = sessionDigest "session"
            sessionFilePath root digest @?= "/work/layout/dist-infector/infector/sessions/" <> sessionFileName digest
        , testCase "places a run's directory below runs under its id, and the capture directory in it" $ do
            run <- runId "0123456789abcdef"
            (runsDirectory root, runDirectory root run, captureDirectory (runDirectory root run))
                @?= ("/work/layout/dist-infector/infector/runs", "/work/layout/dist-infector/infector/runs/0123456789abcdef", "/work/layout/dist-infector/infector/runs/0123456789abcdef/captures")
        , testCase "numbers the suites from 1 in the ascending order of their ids" $
            Map.toList (numberedSuites (Map.fromList [("layout:test:b", 'b'), ("layout:test:a", 'a'), ("other:test:a", 'o')])) @?= [("layout:test:a", (1, 'a')), ("layout:test:b", (2, 'b')), ("other:test:a", (3, 'o'))]
        , testCase "places a baseline's trace directory and a mutant run's files in a run's directory" $ do
            mutant <- either (assertFailure . show) pure (parseMutantId "fedcba9876543210")
            (baselineTraceDirectory "/work/run" 2, mutantRunPaths "/work/run" mutant 3)
                @?= ("/work/run/baseline/2", MutantRunPaths "/work/run/mutants/fedcba9876543210/3/trace" "/work/run/mutants/fedcba9876543210/3/stdout" "/work/run/mutants/fedcba9876543210/3/stderr")
        , testCase "places a baseline's output files beside its trace directory, never inside it" $
            baselineOutputPaths "/work/run" 2 @?= BaselineOutputPaths "/work/run/baseline/2.stdout" "/work/run/baseline/2.stderr"
        , testCase "takes the other run ids among the entries of runs as earlier runs, in ascending order" $ do
            run <- runId "0123456789abcdef"
            digitsOf (earlierRuns run ["fedcba9876543210", "0123456789abcdef", "notes", "FEDCBA9876543210", ".DS_Store", "0000000000000001", "0123456789abcde", "fedcba9876543210"])
                @?= ["0000000000000001", "fedcba9876543210"]
        , testProperty "never takes the current run or another name as an earlier run, and takes every other run id" (property earlier)
        ]
  where
    root :: FilePath
    root = "/work/layout"

    manifestNames :: [(FilePath, Bool)]
    manifestNames =
        [ ("/work/layout/dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0/build/Layout.infector.json", True)
        , ("Layout.infector.json", True)
        , ("Layout.json", False)
        , ("Layout.infector.json.tmp", False)
        , ("infector.json", False)
        ]

-- | The digits of run ids, in their order.
digitsOf :: [RunId] -> [String]
digitsOf runs = [Text.unpack (renderDigest digest) | RunId digest <- runs]

runId :: Text -> IO RunId
runId digits = either (\rejection -> assertFailure ("expected a run id, but got " <> show rejection)) (pure . RunId) (parseDigest digits)

-- | Entries of the runs directory: run ids, the current one often among them, and other names.
earlier :: PropertyT IO ()
earlier = do
    current <- forAll genRunDigits
    entries <- forAll (Gen.list (Range.linear 0 6) (Gen.frequency [(1, pure current), (3, genRunDigits), (2, Gen.element ["notes", ".DS_Store", "FEDCBA9876543210", "0123"])]))
    run <- evalEither (RunId <$> parseDigest (Text.pack current))
    cover 10 "the current run is among the entries" (current `elem` entries)
    cover 10 "another run is among the entries" (any (\entry -> entry /= current && isRunId entry) entries)
    digitsOf (earlierRuns run entries) === sort [entry | entry <- Set.toList (Set.fromList entries), entry /= current, isRunId entry]
  where
    genRunDigits :: Gen String
    genRunDigits = Gen.string (Range.singleton 16) (Gen.element ("0123456789abcdef" :: String))

    isRunId :: FilePath -> Bool
    isRunId entry = length entry == 16 && all (`elem` ("0123456789abcdef" :: String)) entry
