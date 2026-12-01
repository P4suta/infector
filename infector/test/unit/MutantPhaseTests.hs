{-# LANGUAGE OverloadedStrings #-}

{- | The mutant phase as a state machine, driven by an oracle of observations with a bound on its runs.
The properties compare the phase with the reach and with the model of its order, so a phase that ends at once can't pass them.
-}
module MutantPhaseTests (mutantPhaseTests) where

import Data.Bifunctor (first)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, PropertyT, annotate, assert, cover, evalEither, failure, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.MutantPhase (MutantPhase (PhaseComplete, RunNext), startMutantPhase)
import Infector.Core.Result (
    Classification (Decided, Undecided),
    MutantStatus (Killed, NotReached, Survived),
    RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut),
    RunObservation (RunObservation),
    Witness (Unwitnessed, Witnessed),
    classifyMutant,
 )
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

mutantPhaseTests :: TestTree
mutantPhaseTests =
    testGroup
        "mutant phase"
        [ testCase "ends at once with no status for no mutant" $
            drive 5 (const passedWithWitness) (startMutantPhase []) @?= Right ([], [])
        , testCase "runs one mutant in its one suite and ends it survived" $ do
            mutant <- mutantId 1
            drive 5 (const passedWithWitness) (startMutantPhase [(mutant, Set.singleton "pkg:test:a")]) @?= Right ([(mutant, "pkg:test:a")], [(mutant, Survived)])
        , testCase "stops a mutant after a kill in the first of its three suites" $ do
            mutant <- mutantId 1
            drive 5 (const failedWithWitness) (startMutantPhase [(mutant, Set.fromList ["pkg:test:c", "pkg:test:a", "pkg:test:b"])]) @?= Right ([(mutant, "pkg:test:a")], [(mutant, Killed)])
        , testCase "ends a mutant without a reaching suite not-reached without a run" $ do
            mutant <- mutantId 1
            drive 5 (const passedWithWitness) (startMutantPhase [(mutant, Set.empty)]) @?= Right ([], [(mutant, NotReached)])
        , testCase "runs the mutants in the given order and each in its suites in ascending order" $ do
            later <- mutantId 2
            earlier <- mutantId 1
            drive 9 (const passedWithWitness) (startMutantPhase [(later, Set.fromList ["pkg:test:b", "pkg:test:a"]), (earlier, Set.singleton "pkg:test:c")])
                @?= Right ([(later, "pkg:test:a"), (later, "pkg:test:b"), (earlier, "pkg:test:c")], [(earlier, Survived), (later, Survived)])
        , testProperty "asks only for runs of the reach, decides every mutant as the classification does, and follows the model's order" (withTests 300 (property phase))
        ]

passedWithWitness :: RunObservation
passedWithWitness = RunObservation Passed Witnessed

failedWithWitness :: RunObservation
failedWithWitness = RunObservation Failed Witnessed

{- | The runs that a phase asks for in their order, and the statuses at its end, given an oracle of observations.
A phase that asks for more runs than the budget fails, so a wrong phase can't loop.
-}
drive :: Int -> ((MutantId, Text) -> RunObservation) -> MutantPhase -> Either String ([(MutantId, Text)], [(MutantId, MutantStatus)])
drive budget oracle step = case step of
    PhaseComplete statuses -> Right ([], Map.toList statuses)
    RunNext mutant suite continue
        | budget <= 0 -> Left "the phase asked for more runs than its budget"
        | otherwise -> first ((mutant, suite) :) <$> drive (budget - 1) oracle (continue (oracle (mutant, suite)))

-- | The mutant id of 16 digits that end in this number.
mutantId :: Int -> IO MutantId
mutantId number = either (\rejection -> assertFailure ("expected a mutant id, but got " <> show rejection)) pure (parseMutantId (digitsOf number))

digitsOf :: Int -> Text
digitsOf number = Text.justifyRight 16 '0' (Text.pack (show number))

{- | The runs of the model: each mutant in the given order, each in its reaching suites in ascending order, until the classification decides it.
A mutant id that appears again counts only at its first place.
-}
model :: [(MutantId, Set Text)] -> ((MutantId, Text) -> RunObservation) -> [(MutantId, Text)]
model reach oracle = concat [runsOf mutant suites [] | (mutant, suites) <- firstPlaces reach]
  where
    runsOf :: MutantId -> Set Text -> [(Text, RunObservation)] -> [(MutantId, Text)]
    runsOf mutant suites made = case classifyMutant (observed suites made) of
        Decided _ -> [(mutant, suite) | (suite, _) <- made]
        Undecided (next :| _) -> runsOf mutant suites (made <> [(next, oracle (mutant, next))])

-- | The reach with the observations made so far, and nothing for each suite without a run.
observed :: Set Text -> [(Text, RunObservation)] -> Map Text (Maybe RunObservation)
observed suites made = Map.union (Map.fromList [(suite, Just observation) | (suite, observation) <- made]) (Map.fromSet (const Nothing) suites)

firstPlaces :: [(MutantId, Set Text)] -> [(MutantId, Set Text)]
firstPlaces = go Set.empty
  where
    go :: Set MutantId -> [(MutantId, Set Text)] -> [(MutantId, Set Text)]
    go seen entries = case entries of
        [] -> []
        (mutant, suites) : rest
            | Set.member mutant seen -> go seen rest
            | otherwise -> (mutant, suites) : go (Set.insert mutant seen) rest

-- | A generated reach in a generated order and an observation for each of its pairs.
phase :: PropertyT IO ()
phase = do
    count <- forAll (Gen.int (Range.linear 0 5))
    mutants <- traverse (evalEither . parseMutantId . digitsOf) [1 .. count]
    reach <- forAll (Gen.shuffle =<< traverse (\mutant -> (mutant,) . Set.fromList <$> Gen.frequency [(1, pure []), (5, Gen.subsequence ["pkg:test:a", "pkg:test:b", "pkg:test:c", "pkg:test:d"])]) mutants)
    observations <- forAll (Map.fromList <$> traverse (\(mutant, suites) -> (mutant,) <$> traverse (const genObservation) (Map.fromSet id suites)) reach)
    let oracle :: (MutantId, Text) -> RunObservation
        oracle (mutant, suite) = fromMaybe passedWithWitness (Map.lookup mutant observations >>= Map.lookup suite)
        pairs :: Int
        pairs = sum [Set.size suites | (_, suites) <- reach]
        killedEarly :: Bool
        killedEarly = or [any (\suite -> oracle (mutant, suite) == failedWithWitness) (drop 1 (reverse (Set.toAscList suites))) | (mutant, suites) <- reach]
    cover 10 "a mutant is killed before its last suite" killedEarly
    cover 10 "a mutant has no reaching suite" (any (Set.null . snd) reach)
    cover 5 "a mutant survives in more than one suite" (any (\(mutant, suites) -> Set.size suites > 1 && all (\suite -> oracle (mutant, suite) == passedWithWitness) suites) reach)
    (runs, ended) <- either (\problem -> annotate problem >> failure) pure (drive pairs oracle (startMutantPhase reach))
    let statuses = Map.fromList ended
        runsOfMutant mutant = [suite | (other, suite) <- runs, other == mutant]
    Map.keysSet statuses === Set.fromList mutants
    assert (all (\(mutant, suite) -> maybe False (Set.member suite) (lookup mutant reach)) runs)
    runs === nub runs
    runs === model reach oracle
    sequence_
        [ do
            let made = [(suite, oracle (mutant, suite)) | suite <- runsOfMutant mutant]
                status = Map.lookup mutant statuses
            (status == Just Survived) === (not (Set.null suites) && Set.toList suites == map fst made && all ((== passedWithWitness) . snd) made)
            (status == Just Killed) === (fmap snd (listToMaybe (reverse made)) == Just failedWithWitness)
            [status | Set.null suites] === [Just NotReached | Set.null suites]
            fmap Decided status === Just (classifyMutant (observed suites made))
        | (mutant, suites) <- reach
        ]
  where
    genObservation :: Gen RunObservation
    genObservation =
        Gen.frequency
            [ (4, pure passedWithWitness)
            , (3, pure failedWithWitness)
            , (1, Gen.element [RunObservation ending witness | ending <- [Passed, Failed, TimedOut, ExceededOutputLimit], witness <- [Witnessed, Unwitnessed]])
            ]
