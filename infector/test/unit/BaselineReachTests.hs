{-# LANGUAGE OverloadedStrings #-}

-- | The suites that reached each mutant in the baseline, from each suite's ending and its trace directory's names.
module BaselineReachTests (baselineReachTests) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (PropertyT, cover, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.Campaign (BaselineRun (BaselineRun), baselineReach)
import Infector.Core.CampaignFailure (CampaignFailure (BaselineFailedIn, UnknownTracedMutant), campaignExitStatus)
import Infector.Core.ExitStatus (exitStatusCode)
import Infector.Core.SuiteRun (ProcessEnding (ExitedWith, KilledBy))
import Infector.Core.Workspace (BaselineOutputPaths (BaselineOutputPaths))
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId, renderMutantId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

baselineReachTests :: TestTree
baselineReachTests =
    testGroup
        "baseline reach"
        [ testCase "maps every mutant to the suites that traced it, a mutant that no suite reached included" $ do
            first <- mutantId "0000000000000001"
            second <- mutantId "0000000000000002"
            third <- mutantId "0000000000000003"
            reach (Set.fromList [first, second, third]) [("layout:test:a", (ExitedWith 0, ["0000000000000001", "0000000000000002"])), ("layout:test:b", (ExitedWith 0, ["0000000000000002"]))]
                @?= Right [(first, ["layout:test:a"]), (second, ["layout:test:a", "layout:test:b"]), (third, [])]
        , testCase "gives no reach for a campaign without mutants" $
            reach Set.empty [("layout:test:a", (ExitedWith 0, []))] @?= Right []
        , testCase "fails a baseline that exited with another status than 0, naming the suite, its ending, and its output files" $ do
            first <- mutantId "0000000000000001"
            reach (Set.singleton first) [("layout:test:a", (ExitedWith 0, [])), ("layout:test:b", (ExitedWith 1, ["0000000000000001"]))]
                @?= Left (BaselineFailedIn "layout:test:b" (ExitedWith 1) "/work/run/layout:test:b.stdout" "/work/run/layout:test:b.stderr")
        , testCase "fails a baseline that a signal ended" $ do
            first <- mutantId "0000000000000001"
            reach (Set.singleton first) [("layout:test:a", (KilledBy 9, []))] @?= Left (BaselineFailedIn "layout:test:a" (KilledBy 9) "/work/run/layout:test:a.stdout" "/work/run/layout:test:a.stderr")
        , testCase "fails a traced name that isn't the id of a mutant of the campaign" $ do
            first <- mutantId "0000000000000001"
            [reach (Set.singleton first) [("layout:test:a", (ExitedWith 0, ["0000000000000001", name]))] | name <- ["fedcba9876543210", "core", "000000000000000A"]]
                @?= [Left (UnknownTracedMutant "layout:test:a" name) | name <- ["fedcba9876543210", "core", "000000000000000A"]]
        , testCase "lets a failed baseline win over an unknown traced name of a suite before it, with the status of a failed baseline" $ do
            first <- mutantId "0000000000000001"
            case reach (Set.singleton first) [("layout:test:a", (ExitedWith 0, ["fedcba9876543210"])), ("layout:test:b", (ExitedWith 1, []))] of
                Left failure@(BaselineFailedIn suite ending _ _) -> (suite, ending, exitStatusCode (campaignExitStatus failure)) @?= ("layout:test:b", ExitedWith 1, 3)
                other -> assertFailure ("expected the failed baseline of layout:test:b, but got " <> show other)
        , testCase "gives each reaching suite the value that the caller gave beside its baseline" $ do
            first <- mutantId "0000000000000001"
            fmap (fmap Map.toList) (baselineReach (Set.singleton first) (Map.fromList [("layout:test:a", (BaselineRun (ExitedWith 0) ["0000000000000001"] (output "layout:test:a"), 'a')), ("layout:test:b", (BaselineRun (ExitedWith 0) ["0000000000000001"] (output "layout:test:b"), 'b')), ("layout:test:c", (BaselineRun (ExitedWith 0) [] (output "layout:test:c"), 'c'))]))
                @?= Right (Map.singleton first [("layout:test:a", 'a'), ("layout:test:b", 'b')])
        , testProperty "maps each generated mutant to exactly the generated suites that traced it" (property reaching)
        ]

-- | The reach as nested lists.
reach :: Set MutantId -> [(Text, (ProcessEnding, [FilePath]))] -> Either CampaignFailure [(MutantId, [Text])]
reach mutants runs = fmap (Map.toList . fmap Map.keys) (baselineReach mutants (Map.fromList [(suite, (BaselineRun ending names (output suite), ())) | (suite, (ending, names)) <- runs]))

-- | Output files named after their suite, so that a failure that names another suite's files differs.
output :: Text -> BaselineOutputPaths
output suite = BaselineOutputPaths ("/work/run/" <> Text.unpack suite <> ".stdout") ("/work/run/" <> Text.unpack suite <> ".stderr")

mutantId :: Text -> IO MutantId
mutantId digits = either (\rejection -> assertFailure ("expected a mutant id, but got " <> show rejection)) pure (parseMutantId digits)

-- | Generated mutants and passing suites that each traced a generated subset of them.
reaching :: PropertyT IO ()
reaching = do
    count <- forAll (Gen.int (Range.linear 1 5))
    mutants <- traverse (evalEither . parseMutantId . Text.justifyRight 16 '0' . Text.pack . show) [1 .. count]
    traces <- forAll (Gen.list (Range.linear 1 3) (Gen.subsequence (map (Text.unpack . renderMutantId) mutants)))
    cover 10 "a mutant has no reaching suite" (any (\mutant -> all (notElem (Text.unpack (renderMutantId mutant))) traces) mutants)
    cover 10 "a mutant has more than one reaching suite" (any (\mutant -> length (filter (elem (Text.unpack (renderMutantId mutant))) traces) > 1) mutants)
    let suites :: [(Text, [FilePath])]
        suites = [(Text.pack ("pkg:test:s" <> show index), names) | (index, names) <- zip [0 :: Int ..] traces]
        expected :: Map MutantId (Set Text)
        expected = Map.fromList [(mutant, Set.fromList [suite | (suite, names) <- suites, Text.unpack (renderMutantId mutant) `elem` names]) | mutant <- mutants]
    reach (Set.fromList mutants) [(suite, (ExitedWith 0, names)) | (suite, names) <- suites] === Right (Map.toList (fmap Set.toList expected))
