{-# LANGUAGE OverloadedStrings #-}

{- | Properties of whole campaigns over generated model worlds.
Each world varies the environment, the random bytes, the number of suites, what each baseline traces, and how each suite treats each mutant.
Every property also requires a step that only a campaign makes, so a program that makes no request can't pass it.
-}
module CampaignProperties (campaignProperties) where

import CampaignWorld (
    Event (MadeDirectories, MadeNewDirectory, RanCabal, RanSuite, RemovedRuns, Wrote),
    RunView (viewEnvironment, viewExecutable),
    SuiteAct (SuiteAct),
    World (worldEnvironment, worldLog, worldRandom),
    interpret,
    (</>),
 )
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List (isPrefixOf, nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, PropertyT, annotate, assert, cover, evalEither, evalMaybe, forAll, forAllWith, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CaptureProtocol (cabalEnvironment, runIdOf, saltFromBytes, snapshotOf)
import Infector.Core.MutantPhase (MutantPhase (PhaseComplete, RunNext), startMutantPhase)
import Infector.Core.Pipeline (RunOutcome)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith))
import Infector.Core.Result (RunEnding (Failed, Passed), RunObservation (RunObservation), Witness (Unwitnessed, Witnessed))
import Infector.Core.RunCampaign (runCampaign)
import Infector.Core.Workspace (captureDirectory, runDirectory)
import Infector.Protocol.MutantIdentity (MutantId, renderMutantId)
import LayoutProject (Fixture (fixtureIds), doctestsExecutable, doctestsId, fixture, projectWorld, root, sessionFile, suiteExecutable, suiteId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

campaignProperties :: TestTree
campaignProperties =
    testGroup
        "campaign properties"
        [ testProperty "writes each report target once with the report's bytes and writes, makes, removes, and runs nothing else outside dist-infector" (withTests 100 (property containment))
        , testProperty "makes one cabal request with exactly the capture's environment of the snapshot and the salt" (withTests 100 (property cabalRequest))
        , testProperty "writes no inherited segment of the snapshot to any file" (withTests 100 (property noInheritedWrite))
        , testProperty "runs the baselines in ascending order of the suites and then exactly the runs that the mutant phase asks for" (withTests 100 (property suiteRuns))
        , testProperty "makes the same requests for the same world and for a world with its environment in another order" (withTests 100 (property determinism))
        ]

-- | A generated world: its suites by id with their executables and acts, the command line, its report targets, and the world itself.
type Generated :: Type
data Generated = Generated
    { generatedSuites :: [(Text, FilePath, [(Maybe String, SuiteAct)])]
    , generatedArguments :: [String]
    , generatedTargets :: [FilePath]
    -- ^ The absolute path of each report target on the command line.
    , generatedWorld :: World
    }

-- | Letters that no other text of the campaign holds, for the values of the snapshot.
inheritedAlphabet :: String
inheritedAlphabet = "\x436\x449\x44E\x44F\x444\x44B"

genWorld :: Fixture -> Gen Generated
genWorld values = do
    let mutants = map (Text.unpack . renderMutantId) (fixtureIds values)
        candidates = [("layout-doctests", doctestsId, doctestsExecutable), ("layout-test", suiteId, suiteExecutable)] :: [(Text, Text, FilePath)]
    chosen <- Gen.element [[candidates !! 1], candidates]
    suites <- traverse (\(name, identifier, executable) -> (name,identifier,executable,) <$> genActs mutants) chosen
    segments <- Gen.list (Range.linear 1 3) (Gen.string (Range.linear 4 8) (Gen.element inheritedAlphabet))
    others <- Gen.list (Range.linear 0 3) ((,) <$> Gen.element ["ALPHA", "BETA", "GAMMA", "LANG"] <*> Gen.string (Range.linear 4 8) (Gen.element inheritedAlphabet))
    salt <- Gen.bytes (Range.singleton 16)
    targets <- take 2 <$> (Gen.shuffle =<< Gen.subsequence [("report.json", root </> "report.json"), ("/work/report.json", "/work/report.json"), ("/work/other.json", "/work/other.json")])
    let base = projectWorld values [(name, executable, acts) | (name, _, executable, acts) <- suites]
        environment = Map.toList (Map.fromList (("PATH", foldr1 (\segment rest -> segment <> ":" <> rest) segments) : ("INFECTOR_ACTIVE", "0000000000000000") : others))
    pure
        Generated
            { generatedSuites = [(identifier, executable, acts) | (_, identifier, executable, acts) <- suites]
            , generatedArguments = ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace"] <> concat [["--report", "json=" <> given] | (given, _) <- targets]
            , generatedTargets = map snd targets
            , generatedWorld = base{worldEnvironment = environment, worldRandom = [salt]}
            }
  where
    genActs :: [String] -> Gen [(Maybe String, SuiteAct)]
    genActs mutants = do
        traced <- Gen.subsequence mutants
        runs <- traverse (\mutant -> (,) (Just mutant) <$> Gen.element [SuiteAct [mutant] (Just (ExitedWith 1)), SuiteAct [mutant] (Just (ExitedWith 0)), SuiteAct [] (Just (ExitedWith 0)), SuiteAct [] (Just (ExitedWith 1))]) mutants
        pure ((Nothing, SuiteAct traced (Just (ExitedWith 0))) : runs)

-- | A generated world and the program's outcome and world at its end.
generatedCampaign :: PropertyT IO (Fixture, Generated, RunOutcome, World)
generatedCampaign = do
    values <- evalEither fixture
    generated <- forAllWith describe (genWorld values)
    (outcome, world) <- evalEither (interpret (generatedWorld generated) (runCampaign ':' (generatedArguments generated)))
    pure (values, generated, outcome, world)
  where
    describe :: Generated -> String
    describe generated = show [(identifier, acts) | (identifier, _, acts) <- generatedSuites generated] <> " " <> show (worldEnvironment (generatedWorld generated)) <> " " <> show (generatedArguments generated)

-- | Whether a path is the directory or lies below it by whole segments, without a segment @..@ or @.@.
below :: FilePath -> FilePath -> Bool
below directory path = directorySegments `isPrefixOf` pathSegments && all (`notElem` ["..", "."]) pathSegments
  where
    directorySegments :: [Text]
    directorySegments = segmentsOf directory
    pathSegments :: [Text]
    pathSegments = segmentsOf path
    segmentsOf :: FilePath -> [Text]
    segmentsOf = filter (not . Text.null) . Text.splitOn "/" . Text.pack

{- | The report targets come from the command line: none, one, or two of them.
A target is relative or absolute.
Each target gets exactly one write, and every target the same bytes.
The program writes, makes, or removes nothing else outside @dist-infector@.
The suites' output files and cabal's build directory lie below @dist-infector@ as well.
-}
containment :: PropertyT IO ()
containment = do
    (values, generated, _, world) <- generatedCampaign
    let events = reverse (worldLog world)
        reports = generatedTargets generated
        inside = below (root </> "dist-infector")
        written = [(path, bytes) | Wrote path bytes True <- events]
        others =
            concat [paths | MadeDirectories paths <- events]
                <> [path | MadeNewDirectory path _ <- events]
                <> [directory </> name | RemovedRuns directory names <- events, name <- names]
                <> [path | Wrote path _ _ <- events, path `notElem` reports]
                <> concat [[standardOutput, standardError] | RanSuite _ standardOutput standardError <- events]
                <> [Text.unpack directory | RanCabal cabalArguments _ _ <- events, Just directory <- map (Text.stripPrefix "--builddir=" . Text.pack) cabalArguments]
    cover 20 "two report targets" (length reports == 2)
    cover 20 "a relative report target" ((root </> "report.json") `elem` reports)
    assert (sessionFile values `elem` map fst written)
    [length [() | (path, _) <- written, path == target] | target <- reports] === map (const 1) reports
    length (nub [bytes | (path, bytes) <- written, path `elem` reports]) === min 1 (length reports)
    [path | Wrote path _ _ <- events, path `elem` reports, (path, True) `notElem` [(other, True) | Wrote other _ True <- events]] === []
    annotate (show [target | target <- others, not (inside target)])
    assert (all inside others)

cabalRequest :: PropertyT IO ()
cabalRequest = do
    (_, generated, _, world) <- generatedCampaign
    bytes <- evalMaybe (case worldRandom (generatedWorld generated) of first : _ -> Just first; [] -> Nothing)
    salt <- evalMaybe (saltFromBytes bytes)
    let captures = captureDirectory (runDirectory root (runIdOf salt))
    expected <- evalEither (either (Left . show) Right (cabalEnvironment ':' salt captures (snapshotOf (worldEnvironment (generatedWorld generated)))))
    [environment | RanCabal _ environment _ <- worldLog world] === [Map.toList expected]

noInheritedWrite :: PropertyT IO ()
noInheritedWrite = do
    (_, generated, _, world) <- generatedCampaign
    let inherited :: [ByteString]
        inherited = [encodeUtf8 (Text.pack segment) | (_, value) <- worldEnvironment (generatedWorld generated), segment <- splitOn value, not (null segment)]
        writes = [(path, bytes) | Wrote path bytes _ <- worldLog world]
    assert (not (null writes))
    annotate (show [path | (path, bytes) <- writes, any (`ByteString.isInfixOf` bytes) inherited])
    assert (not (any (\(_, bytes) -> any (`ByteString.isInfixOf` bytes) inherited) writes))
  where
    splitOn :: String -> [String]
    splitOn value = case break (== ':') value of
        (segment, []) -> [segment]
        (segment, _ : rest) -> segment : splitOn rest

suiteRuns :: PropertyT IO ()
suiteRuns = do
    (values, generated, _, world) <- generatedCampaign
    let suites = generatedSuites generated
        suiteOf :: FilePath -> Text
        suiteOf executable = case [identifier | (identifier, other, _) <- suites, other == executable] of
            identifier : _ -> identifier
            [] -> "unknown"
        runs = [(suiteOf (viewExecutable view), lookup "INFECTOR_ACTIVE" (viewEnvironment view)) | RanSuite view _ _ <- reverse (worldLog world)]
        baselines = [(identifier, Nothing) | (identifier, _, _) <- suites] :: [(Text, Maybe String)]
        actOf :: Text -> Maybe String -> Maybe SuiteAct
        actOf identifier active = lookup active (concat [acts | (other, _, acts) <- suites, other == identifier])
        reach :: Map MutantId (Set Text)
        reach = Map.fromList [(mutant, Set.fromList [identifier | (identifier, _, _) <- suites, Just (SuiteAct traced _) <- [actOf identifier Nothing], Text.unpack (renderMutantId mutant) `elem` traced]) | mutant <- fixtureIds values]
        oracle :: MutantId -> Text -> RunObservation
        oracle mutant identifier = case actOf identifier (Just (Text.unpack (renderMutantId mutant))) of
            Just (SuiteAct traced ending) -> RunObservation (if ending == Just (ExitedWith 0) then Passed else Failed) (if Text.unpack (renderMutantId mutant) `elem` traced then Witnessed else Unwitnessed)
            Nothing -> RunObservation Failed Unwitnessed
    cover 10 "a mutant runs in two suites" (any ((> 1) . Set.size) (Map.elems reach) && length suites > 1)
    expectedRuns <- evalEither (drive 100 oracle (startMutantPhase (Map.map (Map.fromSet id) reach)))
    runs === baselines <> [(identifier, Just (Text.unpack (renderMutantId mutant))) | (mutant, identifier) <- expectedRuns]
  where
    drive :: Int -> (MutantId -> Text -> RunObservation) -> MutantPhase Text -> Either String [(MutantId, Text)]
    drive budget oracle step = case step of
        PhaseComplete _ -> Right []
        RunNext mutant identifier _ continue
            | budget <= 0 -> Left "the phase asked for more runs than its budget"
            | otherwise -> ((mutant, identifier) :) <$> drive (budget - 1) oracle (continue (oracle mutant identifier))

determinism :: PropertyT IO ()
determinism = do
    (_, generated, _, world) <- generatedCampaign
    assert (not (null [() | RanCabal{} <- worldLog world]))
    (_, again) <- evalEither (interpret (generatedWorld generated) (runCampaign ':' (generatedArguments generated)))
    worldLog again === worldLog world
    shuffled <- forAll (Gen.shuffle (worldEnvironment (generatedWorld generated)))
    (_, reordered) <- evalEither (interpret (generatedWorld generated){worldEnvironment = shuffled} (runCampaign ':' (generatedArguments generated)))
    worldLog reordered === worldLog world
