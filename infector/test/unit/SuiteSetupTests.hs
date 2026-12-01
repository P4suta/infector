{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The matching of the plan's local test suites with their captures, and the setup of each suite.
Every environment here is synthetic, and no test reads the environment of the process.
-}
module SuiteSetupTests (suiteSetupTests) where

import CompositionExamples (composedOf, observedComposed)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, PropertyT, annotate, cover, evalMaybe, failure, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.BuildPlan (LocalTestSuite (LocalTestSuite, suiteExecutable, suiteId))
import Infector.Core.Campaign (CanonicalCapture (CanonicalCapture), CanonicalSuite (CanonicalSuite), canonicalSuiteSetups, decodedCaptures)
import Infector.Core.CampaignFailure (
    CampaignFailure (CaptureWithRelativeExecutable, CaptureWithoutSuite, DuplicateCaptures, PlanWithoutLocalTestSuite, SharedSuiteExecutable, SuiteWithoutCapture, SuiteWithoutExecutable, UndecodableCapture, UnresolvableCapture),
    renderCampaignFailure,
 )
import Infector.Core.CaptureFile (CaptureFile (CaptureFile, captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory), CaptureFileFailure (MalformedCaptureJson))
import Infector.Core.CaptureProtocol (Salt, Snapshot, nameFingerprint, runIdOf, saltFromBytes, snapshotOf)
import Infector.Core.EnvironmentChange (
    Observation (Observation),
    ObservedChange (ObservedSet),
    ResolutionFailure (StaleCapture),
    SearchPathItem (AddedSegment, InheritedValue),
    VariableChange (Removed, SetTo),
 )
import Infector.Core.SuiteRun (SuiteSetup (setupArguments, setupChanges, setupEnvironment, setupExecutable, setupWorkingDirectory))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

suiteSetupTests :: TestTree
suiteSetupTests =
    testGroup
        "suite setups"
        [ testCase "matches each suite with its capture and resolves its environment" $ do
            salt <- fixedSalt
            setups salt [layoutSuite, doctestsSuite] [("/work/run/captures/b.json", Right (doctestsCapture salt)), ("/work/run/captures/a.json", Right (layoutCapture salt))]
                @?= Right
                    [
                        ( "layout:test:doctests"
                        , (doctestsExecutable, [], "/work/layout", [("API_TOKEN", secret), ("HOME", "/work/home"), ("OLD", "1"), ("PATH", "/work/bin:/usr/bin")], [])
                        )
                    ,
                        ( "layout:test:layout-test"
                        ,
                            ( layoutExecutable
                            , ["--hide-successes"]
                            , "/work/layout"
                            , [("API_TOKEN", secret), ("HASKELL_DIST_DIR", "/work/layout/dist"), ("HOME", "/work/home"), ("PATH", "/work/layout/bin:/work/bin:/usr/bin")]
                            , [("HASKELL_DIST_DIR", SetTo "/work/layout/dist"), ("OLD", Removed), ("PATH", composedOf (AddedSegment "/work/layout/bin" :| [InheritedValue]))]
                            )
                        )
                    ]
        , testCase "refuses a plan without a local test suite before any capture counts" $ do
            salt <- fixedSalt
            [setups salt [] captures | captures <- [[], [("/work/run/captures/a.json", Right (layoutCapture salt))]]] @?= replicate 2 (Left PlanWithoutLocalTestSuite)
        , testCase "refuses a suite without a bin-file" $ do
            salt <- fixedSalt
            setups salt [layoutSuite, LocalTestSuite "layout:test:doctests" Nothing (Just "/work/layout/dist")] [("/work/run/captures/a.json", Right (layoutCapture salt))]
                @?= Left (SuiteWithoutExecutable "layout:test:doctests")
        , testCase "refuses a suite without a capture" $ do
            salt <- fixedSalt
            setups salt [layoutSuite, doctestsSuite] [("/work/run/captures/a.json", Right (layoutCapture salt))] @?= Left (SuiteWithoutCapture "layout:test:doctests")
        , testCase "refuses a capture of an executable that no suite has" $ do
            salt <- fixedSalt
            setups salt [layoutSuite] [("/work/run/captures/a.json", Right (layoutCapture salt)), ("/work/run/captures/c.json", Right (doctestsCapture salt))]
                @?= Left (CaptureWithoutSuite "/work/run/captures/c.json")
        , testCase "refuses two captures of one executable, naming them in ascending order" $ do
            salt <- fixedSalt
            setups salt [layoutSuite] [("/work/run/captures/b.json", Right (layoutCapture salt)), ("/work/run/captures/a.json", Right (layoutCapture salt))]
                @?= Left (DuplicateCaptures layoutExecutable ["/work/run/captures/a.json", "/work/run/captures/b.json"])
        , testCase "refuses two suites with one bin-file, naming the executable and the suites in ascending order" $ do
            salt <- fixedSalt
            setups salt [LocalTestSuite "layout:test:twin" (Just layoutExecutable) (Just "/work/layout/dist"), layoutSuite] [("/work/run/captures/a.json", Right (layoutCapture salt))]
                @?= Left (SharedSuiteExecutable layoutExecutable ["layout:test:layout-test", "layout:test:twin"])
        , testCase "refuses a capture that doesn't decode, naming its path" $ do
            salt <- fixedSalt
            setups salt [layoutSuite] [("/work/run/captures/a.json", Right (layoutCapture salt)), ("/work/run/captures/z.json", Left MalformedCaptureJson)]
                @?= Left (UndecodableCapture "/work/run/captures/z.json" MalformedCaptureJson)
        , testCase "refuses a capture of another campaign's run, naming its path" $ do
            salt <- fixedSalt
            other <- saltOf [2 .. 17]
            setups salt [doctestsSuite] [("/work/run/captures/b.json", Right (doctestsCapture other))] @?= Left (UnresolvableCapture "/work/run/captures/b.json" StaleCapture)
        , testCase "matches a capture that cabal spelled with /./ by the file that it names, and keeps cabal's spelling for the runs" $ do
            salt <- fixedSalt
            let spelled = (layoutCapture salt){captureExecutable = Text.pack (spelledAs layoutExecutable)}
            fmap (map (\(suite, (executable, _, _, _, _)) -> (suite, executable))) (setups salt [layoutSuite] [("/work/run/captures/a.json", Right spelled)])
                @?= Right [("layout:test:layout-test", spelledAs layoutExecutable)]
        , testCase "refuses two captures that spell one file differently, naming the canonical path" $ do
            salt <- fixedSalt
            let spelled = (layoutCapture salt){captureExecutable = Text.pack (spelledAs layoutExecutable)}
            setups salt [layoutSuite] [("/work/run/captures/b.json", Right spelled), ("/work/run/captures/a.json", Right (layoutCapture salt))]
                @?= Left (DuplicateCaptures layoutExecutable ["/work/run/captures/a.json", "/work/run/captures/b.json"])
        , testCase "refuses two suites whose bin-files spell one file differently, naming the canonical path" $ do
            salt <- fixedSalt
            setups salt [LocalTestSuite "layout:test:twin" (Just (spelledAs layoutExecutable)) (Just "/work/layout/dist"), layoutSuite] [("/work/run/captures/a.json", Right (layoutCapture salt))]
                @?= Left (SharedSuiteExecutable layoutExecutable ["layout:test:layout-test", "layout:test:twin"])
        , testCase "decodes the captures in ascending order of their paths, after the check for a local test suite" $ do
            salt <- fixedSalt
            [fmap (map fst) (decodedCaptures suites captures) | (suites, captures) <- [([layoutSuite], [("/work/run/captures/b.json", Right (doctestsCapture salt)), ("/work/run/captures/a.json", Right (layoutCapture salt))]), ([], [("/work/run/captures/z.json", Left MalformedCaptureJson)])]]
                @?= [Right ["/work/run/captures/a.json", "/work/run/captures/b.json"], Left PlanWithoutLocalTestSuite]
        , testCase "refuses a capture whose executable isn't absolute, naming the first such capture, after the decoding and the check for a suite" $ do
            salt <- fixedSalt
            let relativeTo :: Text -> Either CaptureFileFailure CaptureFile
                relativeTo executable = Right ((layoutCapture salt){captureExecutable = executable})
                cases :: [([LocalTestSuite], [(FilePath, Either CaptureFileFailure CaptureFile)])]
                cases =
                    [ ([layoutSuite], [("/work/run/captures/a.json", Right (layoutCapture salt)), ("/work/run/captures/b.json", relativeTo "dist/layout-test")])
                    , ([layoutSuite], [("/work/run/captures/c.json", relativeTo "./layout-test"), ("/work/run/captures/b.json", relativeTo "")])
                    , ([layoutSuite], [("/work/run/captures/a.json", relativeTo "dist/layout-test"), ("/work/run/captures/z.json", Left MalformedCaptureJson)])
                    , ([], [("/work/run/captures/a.json", relativeTo "dist/layout-test")])
                    ]
            [fmap (map fst) (decodedCaptures suites captures) | (suites, captures) <- cases]
                @?= [ Left (CaptureWithRelativeExecutable "/work/run/captures/b.json" "dist/layout-test")
                    , Left (CaptureWithRelativeExecutable "/work/run/captures/b.json" "")
                    , Left (UndecodableCapture "/work/run/captures/z.json" MalformedCaptureJson)
                    , Left PlanWithoutLocalTestSuite
                    ]
        , testProperty "matches suites and captures in any order and any spelling, and no failure holds a value of the environment" (property matching)
        ]

{- | The setups as lists of their parts, since a setup has no 'Show' instance.
The captures go through 'decodedCaptures' first, and then each suite and each capture gets its canonical path, as the program asks for them.
-}
setups :: Salt -> [LocalTestSuite] -> [(FilePath, Either CaptureFileFailure CaptureFile)] -> Either CampaignFailure [(Text, (FilePath, [String], FilePath, [(String, String)], [(Text, VariableChange)]))]
setups salt suites captures = fmap (Map.toList . fmap view) (matched salt snapshot suites captures)
  where
    view :: SuiteSetup -> (FilePath, [String], FilePath, [(String, String)], [(Text, VariableChange)])
    view setup = (setupExecutable setup, setupArguments setup, setupWorkingDirectory setup, Map.toList (setupEnvironment setup), Map.toList (setupChanges setup))

-- | The setups of the two decisions in the order of the program, with the canonical paths that 'canonicalOf' gives.
matched :: Salt -> Snapshot -> [LocalTestSuite] -> [(FilePath, Either CaptureFileFailure CaptureFile)] -> Either CampaignFailure (Map.Map Text SuiteSetup)
matched salt environment suites captures = do
    decoded <- decodedCaptures suites captures
    canonicalSuiteSetups
        ':'
        salt
        environment
        [CanonicalSuite (suiteId suite) (canonicalOf <$> suiteExecutable suite) | suite <- suites]
        [CanonicalCapture path capture (canonicalOf (Text.unpack (captureExecutable capture))) | (path, capture) <- decoded]

{- | The canonical path of a synthetic path, which drops each @/./@ segment.
The synthetic paths hold no link and no @..@, so that's the whole canonicalization here.
-}
canonicalOf :: FilePath -> FilePath
canonicalOf = Text.unpack . Text.replace "/./" "/" . Text.pack

-- | A path of the package as cabal spells it when it starts a suite: the package's directory, @/./@, and the rest.
spelledAs :: FilePath -> FilePath
spelledAs = Text.unpack . Text.replace "/work/layout/" "/work/layout/./" . Text.pack

-- | The value of the snapshot's secret variable, which no failure may hold.
secret :: String
secret = "SECRETBAIT-value"

snapshotEntries :: [(String, String)]
snapshotEntries = [("PATH", "/work/bin:/usr/bin"), ("HOME", "/work/home"), ("OLD", "1"), ("API_TOKEN", secret)]

snapshot :: Snapshot
snapshot = snapshotOf snapshotEntries

layoutExecutable :: FilePath
layoutExecutable = "/work/layout/dist/build/layout-test/layout-test"

doctestsExecutable :: FilePath
doctestsExecutable = "/work/layout/dist/build/doctests/doctests"

layoutSuite :: LocalTestSuite
layoutSuite = LocalTestSuite "layout:test:layout-test" (Just layoutExecutable) (Just "/work/layout/dist")

doctestsSuite :: LocalTestSuite
doctestsSuite = LocalTestSuite "layout:test:doctests" (Just doctestsExecutable) (Just "/work/layout/dist")

-- | The capture of the layout suite: a set variable, a composed search path, and a removed variable.
layoutCapture :: Salt -> CaptureFile
layoutCapture salt =
    CaptureFile
        { captureRun = runIdOf salt
        , captureExecutable = Text.pack layoutExecutable
        , captureArguments = ["--hide-successes"]
        , captureWorkingDirectory = "/work/layout"
        , captureObservation =
            Observation
                (Map.fromList [("HASKELL_DIST_DIR", ObservedSet "/work/layout/dist"), ("PATH", observedComposed (AddedSegment "/work/layout/bin" :| [InheritedValue]))])
                (Set.singleton (nameFingerprint salt "OLD"))
        }

-- | The capture of the doctests suite, which changed nothing.
doctestsCapture :: Salt -> CaptureFile
doctestsCapture salt = CaptureFile (runIdOf salt) (Text.pack doctestsExecutable) [] "/work/layout" (Observation Map.empty Set.empty)

fixedSalt :: IO Salt
fixedSalt = saltOf [1 .. 16]

saltOf :: [Integer] -> IO Salt
saltOf bytes = maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack (map fromInteger bytes)))

-- | One defect of the suites and captures, or none.
type Defect :: Type
data Defect
    = NoDefect
    | DroppedCapture
    | ExtraCapture
    | DuplicatedCapture
    | SuiteWithoutBinFile
    | UndecodableExtra
    | StaleRun
    deriving stock (Bounded, Enum, Eq, Show)

{- | For generated suites, their captures in a generated order and spelling, and one generated defect, the result follows the defect.
A defect makes exactly one rule fail, and no failure's rendering or 'show' holds the snapshot's secret value.
-}
matching :: PropertyT IO ()
matching = do
    count <- forAll (Gen.int (Range.linear 1 4))
    defect <- forAll (Gen.enumBounded :: Gen Defect)
    mapM_ (\each -> cover 5 (fromString (show each)) (defect == each)) [minBound .. maxBound]
    target <- forAll (Gen.int (Range.linear 0 (count - 1)))
    arguments <- forAll (Gen.list (Range.singleton count) (Gen.list (Range.linear 0 2) (Gen.element ["--hide-successes", "--pattern=a b", "+RTS"])))
    spellings <- forAll (Gen.list (Range.singleton count) Gen.bool)
    cover 10 "a capture spells its executable with /./" (or spellings)
    salt <- evalMaybe (saltFromBytes (ByteString.pack [1 .. 16]))
    other <- evalMaybe (saltFromBytes (ByteString.pack [2 .. 17]))
    let ids :: [Text]
        ids = [Text.pack ("pkg:test:s" <> show index) | index <- [0 .. count - 1]]
        bins :: [FilePath]
        bins = ["/work/dist/s" <> show index <> "/s" <> show index | index <- [0 .. count - 1]]
        -- The other spelling of one file: with /./ after /work, or without it.
        respelled :: FilePath -> FilePath
        respelled bin = if "/work/./" `Text.isPrefixOf` Text.pack bin then canonicalOf bin else "/work/./" <> drop (length ("/work/" :: String)) bin
        -- The spelling of each capture's executable, which cabal may choose.
        spelledBins :: [FilePath]
        spelledBins = [if spelled then respelled bin else bin | (spelled, bin) <- zip spellings bins]
        capturePath :: Int -> FilePath
        capturePath index = "/work/run/captures/" <> show index <> ".json"
        captureOf :: Salt -> FilePath -> [String] -> Either CaptureFileFailure CaptureFile
        captureOf run bin args = Right (CaptureFile (runIdOf run) (Text.pack bin) (map Text.pack args) "/work/pkg" (Observation Map.empty Set.empty))
        suites :: [LocalTestSuite]
        suites = [LocalTestSuite suite (if defect == SuiteWithoutBinFile && index == target then Nothing else Just bin) Nothing | (index, suite, bin) <- zip3 [0 ..] ids bins]
        ownCaptures :: [(FilePath, Either CaptureFileFailure CaptureFile)]
        ownCaptures =
            [ (capturePath index, captureOf (if defect == StaleRun && index == target then other else salt) bin args)
            | (index, bin, args) <- zip3 [0 :: Int ..] spelledBins arguments
            , not (defect `elem` [DroppedCapture, SuiteWithoutBinFile] && index == target)
            ]
        extra :: [(FilePath, Either CaptureFileFailure CaptureFile)]
        extra = case defect of
            ExtraCapture -> [("/work/run/captures/extra.json", captureOf salt "/work/dist/other/other" [])]
            DuplicatedCapture -> [("/work/run/captures/duplicate.json", captureOf salt (respelled (bins !! target)) [])]
            UndecodableExtra -> [("/work/run/captures/undecodable.json", Left MalformedCaptureJson)]
            _ -> []
    captures <- forAll (Gen.shuffle (ownCaptures <> extra))
    let result = matched salt bait suites captures
    case (defect, result) of
        (NoDefect, Right found) ->
            [(suite, (setupExecutable setup, setupArguments setup)) | (suite, setup) <- Map.toList found] === sort (zip ids (zip spelledBins arguments))
        (NoDefect, Left problem) -> annotate (show problem) >> failure
        (_, Right _) -> annotate "expected a failure" >> failure
        (_, Left problem) -> do
            problem
                === case defect of
                    DroppedCapture -> SuiteWithoutCapture (ids !! target)
                    ExtraCapture -> CaptureWithoutSuite "/work/run/captures/extra.json"
                    DuplicatedCapture -> DuplicateCaptures (bins !! target) (sort [capturePath target, "/work/run/captures/duplicate.json"])
                    SuiteWithoutBinFile -> SuiteWithoutExecutable (ids !! target)
                    UndecodableExtra -> UndecodableCapture "/work/run/captures/undecodable.json" MalformedCaptureJson
                    _ -> UnresolvableCapture (capturePath target) StaleCapture
            filter (Text.isInfixOf "SECRETBAIT") [Text.pack (show problem), renderCampaignFailure problem] === []
  where
    bait :: Snapshot
    bait = snapshotOf [("PATH", "/work/SECRETBAIT:/work/bin"), ("API_TOKEN", "SECRETBAIT-token")]
