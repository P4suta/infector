{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The pure steps of the command that matches the pinned dependencies with the published advisories.
The recorded JSON below @policy/fixtures/advisories/scans@ comes from offline scans of @osv-scanner@ 2.7.1 with @--config /dev/null@.
Each scanned a synthetic freeze file of the fixtures, never the repository's, and the paths of the scanned files read as paths below @/work@.
The scans ended with these statuses: @control-match@ 1, @no-match@ 0, @ignored-base@ 1, @unfixed-dependency@ 1, and @second-package@ 1.
-}
module AdvisoriesTests (advisoriesTests) where

import Data.Aeson (Key, Value (Array, Null, Object, String), decodeStrict, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Kind (Type)
import Data.List (isInfixOf, nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Harness (locateEnvironment)
import Hedgehog (Gen, Property, cover, evalIO, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Policy.Advisories (
    Advisory (Advisory),
    AdvisoryStep (ControlStep, CountStep, PinStep, RefreshStep, ScanStep),
    ScannerInvocation (invocationArguments),
    StepResult (StepFailed, StepNotRun, StepPassed),
    ToolRun (ToolEnded, ToolMissing),
    advisoryReport,
    controlInvocation,
    controlStep,
    countStep,
    freezePins,
    pinnedVersion,
    refreshInvocation,
    refreshStep,
    runAdvisories,
    scanAdvisories,
    scanInvocation,
    scanStep,
    scannedPackages,
    versionInvocation,
    versionStep,
 )
import Infector.Policy.Gate (Environment (repositoryRoot))
import Infector.Policy.GuardedIgnores (GuardRule (RestrictedFunction), GuardedIgnore (GuardedIgnore), guardedAdvisories)
import Infector.Policy.Report (Report (Report))
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

advisoriesTests :: TestTree
advisoriesTests = testGroup "advisories" [invocationTests, pinTests, stepTests, scanTests, countTests, runTests, reportTests]

-- | A fixture of the advisory command by its path below @policy/fixtures/advisories@.
advisoryFixture :: FilePath -> IO ByteString
advisoryFixture name = do
    environment <- locateEnvironment
    ByteString.readFile (repositoryRoot environment </> "policy" </> "fixtures" </> "advisories" </> name)

-- | The arguments of every scan, before the ones of its step.
scanPrefix :: [String]
scanPrefix = ["scan", "source", "--offline", "--config", "/dev/null"]

invocationTests :: TestTree
invocationTests =
    testGroup
        "invocations"
        [ testCase "asks for the version with --version and then --offline, and runs every scan offline and with the empty configuration" $
            map invocationArguments [versionInvocation, refreshInvocation, controlInvocation, scanInvocation]
                @?= [ ["--version", "--offline"]
                    , scanPrefix <> ["--download-offline-databases", "--format", "json", "--all-packages", "--lockfile", "cabal.project.freeze:policy/fixtures/advisories/rejected/known-advisory/cabal.project.freeze"]
                    , scanPrefix <> ["--format", "json", "--all-packages", "--lockfile", "cabal.project.freeze:policy/fixtures/advisories/rejected/known-advisory/cabal.project.freeze"]
                    , scanPrefix <> ["--format", "json", "--all-packages", "--lockfile", "cabal.project.freeze:cabal.project.freeze"]
                    ]
        , testCase "passes --offline to every run, the query of the version included" $
            ["--offline" `elem` invocationArguments invocation | invocation <- [versionInvocation, refreshInvocation, controlInvocation, scanInvocation]]
                @?= [True, True, True, True]
        , testCase "passes --config /dev/null to every scan, and no configuration to the query of the version" $
            [ (["--config", "/dev/null"] `isInfixOf` arguments, "--config" `elem` arguments)
            | invocation <- [versionInvocation, refreshInvocation, controlInvocation, scanInvocation]
            , let arguments = invocationArguments invocation
            ]
                @?= [(False, False), (True, True), (True, True), (True, True)]
        ]

-- | The table @tools@ of a @mise.toml@ with these further lines.
miseFile :: ByteString -> ByteString
miseFile further = "[tools]\nghc = \"ref:9.14.1\"\ncabal = \"3.16.1.0\"\n" <> further <> "\n[tasks.check]\nrun = \"cabal run\"\n"

pinTests :: TestTree
pinTests =
    testGroup
        "pin"
        [ testCase "takes the exact version that the table tools pins for the scanner" $
            pinnedVersion (miseFile "osv-scanner = \"2.7.1\"\n") @?= Right "2.7.1"
        , testCase "says that mise.toml pins no version when no line names the scanner, or one names it outside the table tools" $
            map pinnedVersion [miseFile "", "[tools]\nghc = \"ref:9.14.1\"\n\n[tasks.advisories]\nosv-scanner = \"2.7.1\"\n"]
                @?= replicate 2 (Left "mise.toml pins no version of osv-scanner")
        , testCase "counts any other form of the line as no pin" $
            map
                pinnedVersion
                [ miseFile "\"osv-scanner\" = \"2.7.1\"\n"
                , miseFile "\"aqua:google/osv-scanner\" = \"2.7.1\"\n"
                , miseFile "osv-scanner = { version = \"2.7.1\" }\n"
                , "[tools]\nghc = \"ref:9.14.1\"\n\n[tools.osv-scanner]\nversion = \"2.7.1\"\n"
                ]
                @?= replicate 4 (Left "mise.toml pins no version of osv-scanner")
        , testCase "refuses a version that isn't exact, naming it" $
            map (pinnedVersion . miseFile) ["osv-scanner = \"2.7\"\n", "osv-scanner = \"latest\"\n"]
                @?= [ Left "mise.toml pins osv-scanner to 2.7, which is no exact version"
                    , Left "mise.toml pins osv-scanner to latest, which is no exact version"
                    ]
        , testCase "takes three numbers of ASCII digits separated by two dots as exact, and names any other version" $
            [pinnedVersion (miseFile (encodeUtf8 ("osv-scanner = \"" <> version <> "\"\n"))) | version <- ["10.0.12", "2.7.1.0", "v2.7.1", "2.7.", ".2.7", "2..7", "2.7.1-rc1", "\xFF12.7.1"]]
                @?= Right "10.0.12" : [Left ("mise.toml pins osv-scanner to " <> version <> ", which is no exact version") | version <- ["2.7.1.0", "v2.7.1", "2.7.", ".2.7", "2..7", "2.7.1-rc1", "\xFF12.7.1"]]
        , testCase "reads only a line that is exactly the pin, split at line feeds with nothing stripped" $
            map
                (pinnedVersion . miseFile)
                [ "osv-scanner=\"2.7.1\"\n"
                , "osv-scanner  = \"2.7.1\"\n"
                , " osv-scanner = \"2.7.1\"\n"
                , "\tosv-scanner = \"2.7.1\"\n"
                , "osv-scanner = \"2.7.1\" \n"
                , "osv-scanner = \"2.7.1\" # the scanner\n"
                , "osv-scanner = \"2.7.1\"\r\n"
                ]
                @?= replicate 7 (Left "mise.toml pins no version of osv-scanner")
        , testCase "starts the table at a line that is exactly [tools] and ends it before the next line that starts with a bracket" $
            map
                pinnedVersion
                [ "[tools] \nosv-scanner = \"2.7.1\"\n"
                , "[tools]\r\nosv-scanner = \"2.7.1\"\n"
                , " [tools]\nosv-scanner = \"2.7.1\"\n"
                , "[tools]\n[settings]\nosv-scanner = \"2.7.1\"\n"
                , "[tools]\n# The scanner of advisories.\n\n [aside]\nosv-scanner = \"2.7.1\"\n"
                ]
                @?= replicate 4 (Left "mise.toml pins no version of osv-scanner") <> [Right "2.7.1"]
        , testCase "takes the first pin line of the table" $
            map (pinnedVersion . miseFile) ["osv-scanner = \"2.7.1\"\nosv-scanner = \"2.6.0\"\n", "osv-scanner = \"2.7\"\nosv-scanner = \"2.7.1\"\n"]
                @?= [Right "2.7.1", Left "mise.toml pins osv-scanner to 2.7, which is no exact version"]
        , testCase "passes the scanner's version line that names the pinned version" $
            versionStep "2.7.1" (ToolEnded ExitSuccess "osv-scanner version: 2.7.1\nosv-scalibr version: 0.5.3\ncommit: n/a\n")
                @?= StepPassed "osv-scanner 2.7.1"
        , testCase "reads only a first line that is exactly the version line with an exact version" $
            ( versionStep "2.7.1" (ToolEnded ExitSuccess "osv-scanner version: 2.7.1")
            , map
                (versionStep "2.7.1" . ToolEnded ExitSuccess)
                [ "osv-scanner version: 2.7.1\r\nosv-scalibr version: 0.5.3\n"
                , "osv-scanner version: 2.7.1 \n"
                , " osv-scanner version: 2.7.1\n"
                , "osv-scanner version:  2.7.1\n"
                , "osv-scanner version: 2.7\n"
                , "osv-scanner version: v2.7.1\n"
                , "\nosv-scanner version: 2.7.1\n"
                , "commit: n/a\nosv-scanner version: 2.7.1\n"
                ]
            )
                @?= (StepPassed "osv-scanner 2.7.1", replicate 8 (StepFailed ["osv-scanner --version printed no version line"]))
        , testCase "compares the whole version, so a line of 2.7.10 fails a pin of 2.7.1, and the reverse" $
            [ versionStep "2.7.1" (ToolEnded ExitSuccess "osv-scanner version: 2.7.10\n")
            , versionStep "2.7.10" (ToolEnded ExitSuccess "osv-scanner version: 2.7.1\n")
            ]
                @?= [ StepFailed ["the scanner's version line names 2.7.10, but mise.toml pins 2.7.1"]
                    , StepFailed ["the scanner's version line names 2.7.1, but mise.toml pins 2.7.10"]
                    ]
        , testCase "fails another version, a missing scanner, and a failed query, naming each" $
            map
                (versionStep "2.7.1")
                [ToolEnded ExitSuccess "osv-scanner version: 2.6.0\nosv-scalibr version: 0.5.2\n", ToolMissing, ToolEnded (ExitFailure 2) "", ToolEnded ExitSuccess "usage\n"]
                @?= [ StepFailed ["the scanner's version line names 2.6.0, but mise.toml pins 2.7.1"]
                    , StepFailed ["osv-scanner isn't on the tool search path"]
                    , StepFailed ["osv-scanner --version exited with status 2"]
                    , StepFailed ["osv-scanner --version printed no version line"]
                    ]
        ]

stepTests :: TestTree
stepTests =
    testGroup
        "refresh and control"
        [ testCase "passes a refresh that completed a scan with status 0 or 1, and fails any other status and a missing scanner" $
            map refreshStep [ToolEnded ExitSuccess "", ToolEnded (ExitFailure 1) "", ToolEnded (ExitFailure 127) "", ToolMissing]
                @?= [ StepPassed "the scanner refreshed its database"
                    , StepPassed "the scanner refreshed its database"
                    , StepFailed ["the refresh exited with status 127"]
                    , StepFailed ["osv-scanner isn't on the tool search path"]
                    ]
        , testCase "passes the control that finds HSEC-2023-0004 in the rejecting fixture with status 1" $ do
            control <- advisoryFixture ("scans" </> "control-match.json")
            controlStep (ToolEnded (ExitFailure 1) control) @?= StepPassed "HSEC-2023-0004 in the rejecting fixture"
        , testCase "fails a control with another status or without the advisory, since the database can't be trusted then" $ do
            noMatch <- advisoryFixture ("scans" </> "no-match.json")
            unfixed <- advisoryFixture ("scans" </> "unfixed-dependency.json")
            map controlStep [ToolEnded ExitSuccess noMatch, ToolEnded (ExitFailure 1) unfixed, ToolEnded (ExitFailure 127) ""]
                @?= [ StepFailed ["the control exited with status 0, not 1, so the database can't be trusted"]
                    , StepFailed ["the control found no HSEC-2023-0004, so the database can't be trusted"]
                    , StepFailed ["the control exited with status 127, not 1, so the database can't be trusted"]
                    ]
        , testCase "fails the control on JSON that the decoder refuses, also when its text holds the control's advisory" $ do
            refused <- withAffected [entryOf "Hackage" "xml-conduit" [[object ["last_affected" .= ("1.9.0.0" :: Text)]]]] <$> advisoryFixture ("scans" </> "control-match.json")
            ("HSEC-2023-0004" `ByteString.isInfixOf` refused, controlStep (ToolEnded (ExitFailure 1) refused))
                @?= ( True
                    , StepFailed ["the control couldn't run, since the decoder can't read HSEC-2023-0004 on xml-conduit: an event of the package holds last_affected, so the database can't be trusted"]
                    )
        , testCase "passes the control whose advisory sits on another package of its scan" $ do
            moved <- rewriteJson (renamedString "xml-conduit" "xml-conduit-fork") <$> advisoryFixture ("scans" </> "control-match.json")
            (scanAdvisories moved, controlStep (ToolEnded (ExitFailure 1) moved))
                @?= (Right [Advisory "HSEC-2023-0004" "xml-conduit-fork" "1.9.0.0" ["1.9.1.0"]], StepPassed "HSEC-2023-0004 in the rejecting fixture")
        ]

-- | An ignore of the advisory on readFloat, on @toml-reader@ this time, whose finding there has a fixed release.
tomlReaderIgnore :: GuardedIgnore
tomlReaderIgnore = GuardedIgnore "HSEC-2023-0007" "toml-reader" "a reason" [RestrictedFunction "readFloat"]

-- | A recorded scan by its name below @policy/fixtures/advisories/scans@.
recordedScan :: FilePath -> IO ByteString
recordedScan name = advisoryFixture ("scans" </> name <> ".json")

scanTests :: TestTree
scanTests =
    testGroup
        "scan"
        [ testCase "takes each advisory with its package, the pinned version, and the fixed versions of that package, in ascending order" $ do
            scans <- traverse recordedScan ["second-package", "unfixed-dependency", "control-match", "no-match"]
            map scanAdvisories scans
                @?= [ Right [Advisory "HSEC-2023-0007" "base" "4.22.0.0" [], Advisory "HSEC-2023-0007" "toml-reader" "0.1.0.0" ["0.2.0.0"]]
                    , Right [Advisory "HSEC-2023-0007" "base" "4.22.0.0" [], Advisory "HSEC-2026-0018" "unordered-containers" "0.2.21" ["0.2.21.1"]]
                    , Right [Advisory "HSEC-2023-0004" "xml-conduit" "1.9.0.0" ["1.9.1.0"]]
                    , Right []
                    ]
        , testCase "reads missing or null vulnerabilities as none, and a missing or null affected as one that names no package" $ do
            recorded <- recordedScan "ignored-base"
            noMatch <- recordedScan "no-match"
            ( map scanAdvisories [noMatch, rewriteJson (nulledMember "vulnerabilities") recorded]
                , map scanAdvisories [rewriteJson (removedMember "affected") recorded, rewriteJson (nulledMember "affected") recorded]
                )
                @?= (replicate 2 (Right []), replicate 2 (refusedBase "no affected entry names the package"))
        , testCase "compares package names and ecosystems as exact strings, case included" $ do
            recorded <- recordedScan "ignored-base"
            let otherCases = [entryOf "hackage" "base" [[introducedAt "3.0.3.1", fixedAt "4.22.1.0"]], entryOf "Hackage" "Base" [[introducedAt "3.0.3.1", fixedAt "4.23.0.0"]]]
            ( scanAdvisories (withAffected (ownEntry [[introducedAt "3.0.3.1"]] : otherCases) recorded)
                , scanAdvisories (withAffected otherCases recorded)
                , scanStep [GuardedIgnore "HSEC-2023-0007" "Base" "a reason" [RestrictedFunction "readFloat"]] (ToolEnded (ExitFailure 1) recorded)
                )
                @?= ( Right [baseFinding []]
                    , refusedBase "no affected entry names the package"
                    , StepFailed ["HSEC-2023-0007: base 4.22.0.0, no fixed version", "the policy list ignores HSEC-2023-0007 on Base, but the scan finds no such advisory"]
                    )
        , testCase "counts a finding once when the scan lists two findings equal in every field" $ do
            recorded <- recordedScan "ignored-base"
            let listedTwice = [rewriteJson (doubledMember "packages") recorded, rewriteJson (doubledMember "vulnerabilities") recorded]
            (map scanAdvisories listedTwice, map (scanStep guardedAdvisories . ToolEnded (ExitFailure 1)) listedTwice)
                @?= (replicate 2 (Right [baseFinding []]), replicate 2 (StepPassed "only ignored advisories match: HSEC-2023-0007 on base 4.22.0.0"))
        , testCase "passes status 1 whose findings the list all ignores, and names each ignored finding" $ do
            ignored <- recordedScan "ignored-base"
            scanStep guardedAdvisories (ToolEnded (ExitFailure 1) ignored) @?= StepPassed "only ignored advisories match: HSEC-2023-0007 on base 4.22.0.0"
        , testCase "fails each finding outside the list, also the ignored advisory on another package" $ do
            scans <- traverse recordedScan ["unfixed-dependency", "second-package"]
            map (scanStep guardedAdvisories . ToolEnded (ExitFailure 1)) scans
                @?= [ StepFailed ["HSEC-2026-0018: unordered-containers 0.2.21, fixed in 0.2.21.1"]
                    , StepFailed ["HSEC-2023-0007: toml-reader 0.1.0.0, fixed in 0.2.0.0"]
                    ]
        , testCase "fails an ignore that matches no finding once the scan ran, and passes such a scan with no ignore" $ do
            noMatch <- recordedScan "no-match"
            (scanStep guardedAdvisories (ToolEnded ExitSuccess noMatch), scanStep [] (ToolEnded ExitSuccess noMatch))
                @?= (StepFailed ["the policy list ignores HSEC-2023-0007 on base, but the scan finds no such advisory"], StepPassed "no advisory matches")
        , testCase "fails an ignore whose finding has a fixed release for its own package, and names the release" $ do
            second <- recordedScan "second-package"
            scanStep [tomlReaderIgnore] (ToolEnded (ExitFailure 1) second)
                @?= StepFailed
                    [ "HSEC-2023-0007: base 4.22.0.0, no fixed version"
                    , "the policy list ignores HSEC-2023-0007 on toml-reader, but toml-reader 0.1.0.0 has a fixed release, 0.2.0.0"
                    ]
        , testCase "fails closed when the status and the findings disagree" $ do
            ignored <- recordedScan "ignored-base"
            noMatch <- recordedScan "no-match"
            [scanStep guardedAdvisories (ToolEnded ExitSuccess ignored), scanStep [] (ToolEnded (ExitFailure 1) noMatch)]
                @?= [ StepFailed ["the scan exited with status 0, but its JSON names an advisory"]
                    , StepFailed ["the scan exited with status 1, but its JSON names no advisory"]
                    ]
        , testCase "says that the scan couldn't run for any other status, for JSON that doesn't decode, and for a missing scanner, never passing" $
            map (scanStep guardedAdvisories) [ToolEnded (ExitFailure 127) "", ToolEnded (ExitFailure 128) "", ToolEnded (ExitFailure 1) "{\"results\": [", ToolMissing]
                @?= [ StepFailed ["the scan couldn't run, status 127"]
                    , StepFailed ["the scan couldn't run, status 128"]
                    , StepFailed ["the scan couldn't run, since its JSON doesn't decode"]
                    , StepFailed ["osv-scanner isn't on the tool search path"]
                    ]
        , fixedReleaseTests
        , unreadShapeTests
        ]

{- | The decoder's refusals of the shapes that it doesn't read in the finding's own entries, over JSON constructed in the test from the recorded scan @ignored-base@.
Each reason names the advisory, the package, and the shape.
-}
unreadShapeTests :: TestTree
unreadShapeTests =
    testGroup
        "shapes that the decoder doesn't read"
        [ testCase "refuses a finding that no affected entry names, also when the only entry of its name lies in another ecosystem" $ do
            recorded <- recordedScan "ignored-base"
            [scanAdvisories (withAffected entries recorded) | entries <- [[entryOf "Hackage" "toml-reader" [[introducedAt "0.1.0.0", fixedAt "0.2.0.0"]]], [entryOf "PyPI" "base" [[introducedAt "1.0"]]], []]]
                @?= replicate 3 (refusedBase "no affected entry names the package")
        , testCase "refuses an own entry without a range, and a range of an own entry without an event" $ do
            recorded <- recordedScan "ignored-base"
            let package = "package" .= object ["ecosystem" .= ("Hackage" :: Text), "name" .= ("base" :: Text)] :: Pair
            [ scanAdvisories (withAffected entries recorded)
              | entries <-
                    [ [object [package]]
                    , [ownEntry [[introducedAt "3.0.3.1"]], object [package, "ranges" .= ([] :: [Value])]]
                    , [ownEntry [[introducedAt "3.0.3.1"], []]]
                    , [object [package, "ranges" .= [object ["type" .= ("ECOSYSTEM" :: Text)]]]]
                    ]
              ]
                @?= map refusedBase (replicate 2 "an affected entry of the package holds no range" <> replicate 2 "a range of the package holds no event")
        , testCase "refuses an event that isn't an object with the one member introduced or fixed and a string, naming what it holds" $ do
            recorded <- recordedScan "ignored-base"
            [scanAdvisories (withAffected [ownEntry [[introducedAt "3.0.3.1", event]]] recorded) | event <- map fst unreadEvents]
                @?= map (refusedBase . snd) unreadEvents
        , testCase "gives the reason of the first refused finding in the JSON's order" $ do
            recorded <- recordedScan "second-package"
            let refusing =
                    withAffected
                        [ entryOf "Hackage" "base" [[object ["last_affected" .= ("4.22.0.0" :: Text)]]]
                        , entryOf "Hackage" "toml-reader" [[object ["limit" .= ("0.2.0.0" :: Text)]]]
                        ]
                        recorded
            map scanAdvisories [refusing, rewriteJson (reversedMember "packages") refusing]
                @?= [ Left "the decoder can't read HSEC-2023-0007 on base: an event of the package holds last_affected"
                    , Left "the decoder can't read HSEC-2023-0007 on toml-reader: an event of the package holds limit"
                    ]
        , testCase "leaves the entries of other packages to themselves, whatever they hold" $
            constructedFinding
                [ ownEntry [[introducedAt "3.0.3.1"]]
                , entryOf "Hackage" "toml-reader" [[introducedAt "0.1.0.0", object ["last_affected" .= ("0.1.0.0" :: Text)]], []]
                , object ["package" .= object ["ecosystem" .= ("Hackage" :: Text), "name" .= ("base-orphans" :: Text)]]
                , entryOf "PyPI" "base" (map (\(event, _) -> [event]) unreadEvents)
                ]
                >>= (@?= (Right [baseFinding []], StepPassed "only ignored advisories match: HSEC-2023-0007 on base 4.22.0.0"))
        ]

-- | The refusal of the finding on base in the recorded scan @ignored-base@, with this shape.
refusedBase :: Text -> Either Text [Advisory]
refusedBase shape = Left ("the decoder can't read HSEC-2023-0007 on base: " <> shape)

-- | Events that the decoder doesn't read, each with the shape that the reason names.
unreadEvents :: [(Value, Text)]
unreadEvents =
    [ (object ["last_affected" .= ("4.22.0.0" :: Text)], "an event of the package holds last_affected")
    , (object ["limit" .= ("4.23.0.0" :: Text)], "an event of the package holds limit")
    , (object ["introduced" .= ("3.0.3.1" :: Text), "fixed" .= ("4.22.1.0" :: Text)], "an event of the package holds several members: fixed, introduced")
    , (object [], "an event of the package holds no member")
    , (object ["fixed" .= (4 :: Int)], "an event of the package holds fixed with a value that isn't a string")
    , (toJSON ("4.22.1.0" :: Text), "an event of the package isn't an object")
    ]

{- | The fixed releases of a finding, over JSON constructed in the test from the recorded scan @ignored-base@.
That scan's one finding is the advisory on base 4.22.0.0 that the list ignores, and each case replaces the finding's @affected@ entries.
-}
fixedReleaseTests :: TestTree
fixedReleaseTests =
    testGroup
        "fixed releases"
        [ testCase "counts a fixed event in the second range of the package's entry alone" $
            constructedFinding [ownEntry [[introducedAt "3.0.3.1"], [introducedAt "4.22.0.0", fixedAt "4.22.1.0"]]]
                >>= (@?= ignoreRefused ["4.22.1.0"])
        , testCase "counts a fixed event in the second entry of the package's name alone" $
            constructedFinding [ownEntry [[introducedAt "3.0.3.1"]], ownEntry [[introducedAt "4.22.0.0", fixedAt "4.22.1.0"]]]
                >>= (@?= ignoreRefused ["4.22.1.0"])
        , testCase "takes the fixed events of an entry with the package's name in another ecosystem as another package's" $
            constructedFinding [ownEntry [[introducedAt "3.0.3.1"]], entryOf "PyPI" "base" [[introducedAt "1.0", fixedAt "1.1"]]]
                >>= (@?= (Right [baseFinding []], StepPassed "only ignored advisories match: HSEC-2023-0007 on base 4.22.0.0"))
        , testCase "names several fixed releases in the record's order, each once, also for a finding outside the list" $ do
            scanned <- withAffected [ownEntry [[introducedAt "3.0.3.1", fixedAt "4.23.0.0"], [fixedAt "4.22.1.0"]], ownEntry [[fixedAt "4.23.0.0"]]] <$> recordedScan "ignored-base"
            (scanAdvisories scanned, scanStep guardedAdvisories (ToolEnded (ExitFailure 1) scanned), scanStep [] (ToolEnded (ExitFailure 1) scanned))
                @?= ( Right [baseFinding ["4.23.0.0", "4.22.1.0"]]
                    , StepFailed ["the policy list ignores HSEC-2023-0007 on base, but base 4.22.0.0 has fixed releases, 4.23.0.0, 4.22.1.0"]
                    , StepFailed ["HSEC-2023-0007: base 4.22.0.0, fixed in 4.23.0.0, 4.22.1.0"]
                    )
        , testProperty "holds the fixed versions of every range of every entry of the package's own, and lets the ignore stand exactly without one" fixedReleaseProperty
        ]

-- | The finding of the recorded scan @ignored-base@ with these fixed releases.
baseFinding :: [Text] -> Advisory
baseFinding = Advisory "HSEC-2023-0007" "base" "4.22.0.0"

-- | The findings and the scan step under 'guardedAdvisories' when the recorded scan @ignored-base@ holds these entries in its finding's @affected@.
constructedFinding :: [Value] -> IO (Either Text [Advisory], StepResult)
constructedFinding entries = do
    scanned <- withAffected entries <$> recordedScan "ignored-base"
    pure (scanAdvisories scanned, scanStep guardedAdvisories (ToolEnded (ExitFailure 1) scanned))

-- | The findings and the scan step when the ignore of base meets a finding with these fixed releases.
ignoreRefused :: [Text] -> (Either Text [Advisory], StepResult)
ignoreRefused releases = (Right [baseFinding releases], StepFailed ["the policy list ignores HSEC-2023-0007 on base, but base 4.22.0.0 " <> releasesText releases])

-- | The words after the finding's package and version in the line of an ignore that a fixed release refuses.
releasesText :: [Text] -> Text
releasesText [release] = "has a fixed release, " <> release
releasesText releases = "has fixed releases, " <> Text.intercalate ", " releases

{- | Scanner JSON with these entries in place of every @affected@ of the recorded bytes.
The test constructs such JSON from a recording, and no scanner wrote it.
Bytes that don't decode stay unchanged.
-}
withAffected :: [Value] -> ByteString -> ByteString
withAffected entries recorded = maybe recorded (ByteString.toStrict . encode . replace) (decodeStrict recorded)
  where
    replace :: Value -> Value
    replace (Object fields) = Object (KeyMap.mapWithKey (\key value -> if key == "affected" then toJSON entries else replace value) fields)
    replace (Array values) = Array (fmap replace values)
    replace other = other

{- | Scanner JSON with this change applied to every value of the recorded bytes, from the leaves up.
The test constructs such JSON from a recording, and no scanner wrote it.
Bytes that don't decode stay unchanged.
-}
rewriteJson :: (Value -> Value) -> ByteString -> ByteString
rewriteJson change recorded = maybe recorded (ByteString.toStrict . encode . rewrite) (decodeStrict recorded)
  where
    rewrite :: Value -> Value
    rewrite (Object fields) = change (Object (fmap rewrite fields))
    rewrite (Array values) = change (Array (fmap rewrite values))
    rewrite other = change other

-- | A change of every object's member of this name that holds an array, with the elements in reverse order.
reversedMember :: Key -> Value -> Value
reversedMember key (Object fields) = Object (KeyMap.mapWithKey (\name value -> if name == key then reversedArray value else value) fields)
  where
    reversedArray :: Value -> Value
    reversedArray (Array values) = toJSON (reverse (toList values))
    reversedArray other = other
reversedMember _ other = other

-- | A change of every object's member of this name that holds an array, with the elements listed twice.
doubledMember :: Key -> Value -> Value
doubledMember key (Object fields) = Object (KeyMap.mapWithKey (\name value -> if name == key then doubledArray value else value) fields)
  where
    doubledArray :: Value -> Value
    doubledArray (Array values) = toJSON (toList values <> toList values)
    doubledArray other = other
doubledMember _ other = other

-- | A change of every object that holds a member of this name, with @null@ in its place.
nulledMember :: Key -> Value -> Value
nulledMember key (Object fields) | KeyMap.member key fields = Object (KeyMap.insert key Null fields)
nulledMember _ other = other

-- | A change of every object without its member of this name.
removedMember :: Key -> Value -> Value
removedMember key (Object fields) = Object (KeyMap.delete key fields)
removedMember _ other = other

-- | A change of every string that equals the first text into the second text.
renamedString :: Text -> Text -> Value -> Value
renamedString old new (String text) | text == old = String new
renamedString _ _ other = other

-- | An entry of @affected@ for a package of base's name in Hackage, the finding's own, with these ranges of events.
ownEntry :: [[Value]] -> Value
ownEntry = entryOf "Hackage" "base"

-- | An entry of @affected@ for the package of this name in this ecosystem, with these ranges of events, each of the type @ECOSYSTEM@.
entryOf :: Text -> Text -> [[Value]] -> Value
entryOf ecosystem name ranges =
    object
        [ "package" .= object ["ecosystem" .= ecosystem, "name" .= name]
        , "ranges" .= [object ["type" .= ("ECOSYSTEM" :: Text), "events" .= events] | events <- ranges]
        ]

-- | An event that introduces the advisory at this version.
introducedAt :: Text -> Value
introducedAt version = object ["introduced" .= version]

-- | An event that names this version as fixed.
fixedAt :: Text -> Value
fixedAt version = object ["fixed" .= version]

-- | An event of a range of the finding's own package, which the decoder reads.
type OwnEvent :: Type
data OwnEvent = Introduced Text | Fixed Text
    deriving stock (Eq, Show)

-- | An entry of @affected@: the finding's own package with ranges of events, or another package with any JSON.
type GeneratedEntry :: Type
data GeneratedEntry = OwnEntry [[OwnEvent]] | OtherEntry Value
    deriving stock (Eq, Show)

-- | The JSON of a generated entry.
generatedValue :: GeneratedEntry -> Value
generatedValue (OwnEntry ranges) = ownEntry [map eventValue events | events <- ranges]
  where
    eventValue :: OwnEvent -> Value
    eventValue (Introduced version) = introducedAt version
    eventValue (Fixed version) = fixedAt version
generatedValue (OtherEntry value) = value

-- | One or more entries of the finding's own package, each with one or more ranges of one or more events, shuffled among entries of other packages.
generatedEntries :: Gen [GeneratedEntry]
generatedEntries = do
    own <- Gen.list (Range.linear 1 3) (OwnEntry <$> Gen.list (Range.linear 1 3) (Gen.list (Range.linear 1 4) ownEvent))
    others <- Gen.list (Range.linear 0 3) (OtherEntry <$> otherEntry)
    Gen.shuffle (own <> others)
  where
    version :: Gen Text
    version = Gen.element ["3.0.3.1", "4.22.0.0", "4.22.1.0", "4.23.0.0"]

    ownEvent :: Gen OwnEvent
    ownEvent = Gen.choice [Introduced <$> version, Fixed <$> version]

    otherEntry :: Gen Value
    otherEntry = do
        (ecosystem, name) <- Gen.element [("Hackage", "toml-reader"), ("Hackage", "base-orphans"), ("PyPI", "base")]
        ranges <- Gen.list (Range.linear 0 2) (Gen.list (Range.linear 0 3) otherEvent)
        pure (entryOf ecosystem name ranges)

    otherEvent :: Gen Value
    otherEvent =
        Gen.choice
            [ introducedAt <$> version
            , fixedAt <$> version
            , (\at -> object ["last_affected" .= at]) <$> version
            , (\at -> object ["limit" .= at]) <$> version
            , (\at -> object ["introduced" .= at, "fixed" .= at]) <$> version
            , pure (toJSON (1 :: Int))
            ]

{- | For any such entries, the finding's fixed releases are the @fixed@ versions of its own entries in their order, each once.
The ignore of base stands exactly when there's none, and otherwise its line names them.
-}
fixedReleaseProperty :: Property
fixedReleaseProperty = property $ do
    recorded <- evalIO (recordedScan "ignored-base")
    entries <- forAll generatedEntries
    let releases = nub [release | OwnEntry ranges <- entries, events <- ranges, Fixed release <- events]
        firstRange = [release | OwnEntry (events : _) <- take 1 [entry | entry@(OwnEntry _) <- entries], Fixed release <- events]
        scanned = withAffected (map generatedValue entries) recorded
    cover 5 "no fixed release" (null releases)
    cover 5 "a fixed release outside the first range of the first own entry" (any (`notElem` firstRange) releases)
    scanAdvisories scanned === Right [baseFinding releases]
    scanStep guardedAdvisories (ToolEnded (ExitFailure 1) scanned)
        === if null releases
            then StepPassed "only ignored advisories match: HSEC-2023-0007 on base 4.22.0.0"
            else StepFailed ["the policy list ignores HSEC-2023-0007 on base, but base 4.22.0.0 " <> releasesText releases]

countTests :: TestTree
countTests =
    testGroup
        "count"
        [ testCase "counts the pins of a freeze file, and no flag of a package or other field" $ do
            freezes <- traverse advisoryFixture [ignoredBaseFreeze, "rejected" </> "unfixed-dependency" </> "cabal.project.freeze", "rejected" </> "known-advisory" </> "cabal.project.freeze"]
            (map freezePins freezes, freezePins "constraints: any.alpha ==1.0,\n             any.alpha +fast,\n             any.beta ==2.0.1,\n             beta -slow\n")
                @?= ([3, 3, 1], 2)
        , testCase "counts the packages of the scanner's JSON, which skips the flags as well, or nothing for JSON that doesn't decode" $ do
            scans <- traverse recordedScan ["ignored-base", "unfixed-dependency"]
            (map scannedPackages scans, scannedPackages "{\"results\": [") @?= ([Just 3, Just 3], Nothing)
        , testCase "fails a scan that lists more packages than the freeze file pins" $ do
            ignored <- recordedScan "ignored-base"
            countStep "constraints: any.base ==4.22.0.0\n" (ToolEnded (ExitFailure 1) ignored)
                @?= StepFailed ["the scan lists 3 packages, but the freeze file pins 1"]
        , testCase "passes a scan that lists a package for every pin, and fails one that lists fewer or doesn't decode" $ do
            freeze <- advisoryFixture ignoredBaseFreeze
            ignored <- recordedScan "ignored-base"
            noMatch <- recordedScan "no-match"
            [ countStep freeze (ToolEnded (ExitFailure 1) ignored)
                , countStep "constraints: any.xml-conduit ==1.9.1.0,\n             any.text ==2.1.3\n" (ToolEnded ExitSuccess noMatch)
                , countStep freeze (ToolEnded (ExitFailure 1) "{\"results\": [")
                ]
                @?= [ StepPassed "3 packages for 3 pins"
                    , StepFailed ["the scan lists 1 package, but the freeze file pins 2"]
                    , StepFailed ["the scan's JSON doesn't decode"]
                    ]
        ]

-- | The accepting fixture's freeze file, whose one finding the list ignores, relative to the fixtures of the advisory command.
ignoredBaseFreeze :: FilePath
ignoredBaseFreeze = "accepted" </> "ignored-base" </> "cabal.project.freeze"

{- | The steps that a run gives with a runner that answers each step's invocation from a table, and the invocations that it received.
A step that the table leaves out would find no scanner.
-}
runWith :: ByteString -> ByteString -> [(ScannerInvocation, ToolRun)] -> IO ([(AdvisoryStep, StepResult)], [ScannerInvocation])
runWith = runWithList guardedAdvisories

-- | The steps and the invocations of a run as in 'runWith', under this list of guarded ignores.
runWithList :: [GuardedIgnore] -> ByteString -> ByteString -> [(ScannerInvocation, ToolRun)] -> IO ([(AdvisoryStep, StepResult)], [ScannerInvocation])
runWithList ignores mise freeze answers = do
    received <- newIORef []
    let runner invocation = do
            modifyIORef received (<> [invocation])
            pure (fromMaybe ToolMissing (lookup invocation answers))
    results <- runAdvisories ignores runner mise freeze
    (,) results <$> readIORef received

runTests :: TestTree
runTests =
    testGroup
        "runAdvisories"
        [ testCase "runs no scanner without a pin and names every later step as not run" $ do
            (results, received) <- runWith (miseFile "") "" []
            (results, received)
                @?= (
                        [ (PinStep, StepFailed ["mise.toml pins no version of osv-scanner"])
                        , (RefreshStep, StepNotRun "because the pin failed")
                        , (ControlStep, StepNotRun "because the pin failed")
                        , (ScanStep, StepNotRun "because the pin failed")
                        , (CountStep, StepNotRun "because the pin failed")
                        ]
                    , []
                    )
        , testCase "runs nothing after the query of the version when the scanner is another version" $ do
            (results, received) <- runWith pinned "" [(versionInvocation, ToolEnded ExitSuccess "osv-scanner version: 2.6.0\n")]
            (take 2 results, received)
                @?= ([(PinStep, StepFailed ["the scanner's version line names 2.6.0, but mise.toml pins 2.7.1"]), (RefreshStep, StepNotRun "because the pin failed")], [versionInvocation])
        , testCase "runs the steps in order and passes each when the scanner answers as for the accepting fixture, whose one finding the list ignores" $ do
            control <- recordedScan "control-match"
            ignored <- recordedScan "ignored-base"
            freeze <- advisoryFixture ignoredBaseFreeze
            (results, received) <- runWith pinned freeze (passing control (ToolEnded (ExitFailure 1) ignored))
            (map snd results, received)
                @?= (
                        [ StepPassed "osv-scanner 2.7.1"
                        , StepPassed "the scanner refreshed its database"
                        , StepPassed "HSEC-2023-0004 in the rejecting fixture"
                        , StepPassed "only ignored advisories match: HSEC-2023-0007 on base 4.22.0.0"
                        , StepPassed "3 packages for 3 pins"
                        ]
                    , [versionInvocation, refreshInvocation, controlInvocation, scanInvocation]
                    )
        , testCase "still counts after a scan that failed on a finding" $ do
            control <- recordedScan "control-match"
            unfixed <- recordedScan "unfixed-dependency"
            freeze <- advisoryFixture ("rejected" </> "unfixed-dependency" </> "cabal.project.freeze")
            (results, _) <- runWith pinned freeze (passing control (ToolEnded (ExitFailure 1) unfixed))
            drop 3 results
                @?= [ (ScanStep, StepFailed ["HSEC-2026-0018: unordered-containers 0.2.21, fixed in 0.2.21.1"])
                    , (CountStep, StepPassed "3 packages for 3 pins")
                    ]
        , testCase "runs the control after a failed refresh, and neither the scan nor the count after a failed control" $ do
            noMatch <- advisoryFixture ("scans" </> "no-match.json")
            (results, received) <-
                runWith
                    pinned
                    ""
                    [ (versionInvocation, ToolEnded ExitSuccess "osv-scanner version: 2.7.1\n")
                    , (refreshInvocation, ToolEnded (ExitFailure 127) "")
                    , (controlInvocation, ToolEnded ExitSuccess noMatch)
                    ]
            (drop 1 results, received)
                @?= (
                        [ (RefreshStep, StepFailed ["the refresh exited with status 127"])
                        , (ControlStep, StepFailed ["the control exited with status 0, not 1, so the database can't be trusted"])
                        , (ScanStep, StepNotRun "because the control failed")
                        , (CountStep, StepNotRun "because the control failed")
                        ]
                    , [versionInvocation, refreshInvocation, controlInvocation]
                    )
        , testCase "runs neither the scan nor the count when the control fails after a refresh that passed" $ do
            noMatch <- advisoryFixture ("scans" </> "no-match.json")
            (results, received) <-
                runWith
                    pinned
                    ""
                    [ (versionInvocation, ToolEnded ExitSuccess "osv-scanner version: 2.7.1\n")
                    , (refreshInvocation, ToolEnded ExitSuccess noMatch)
                    , (controlInvocation, ToolEnded ExitSuccess noMatch)
                    ]
            (drop 1 results, received)
                @?= (
                        [ (RefreshStep, StepPassed "the scanner refreshed its database")
                        , (ControlStep, StepFailed ["the control exited with status 0, not 1, so the database can't be trusted"])
                        , (ScanStep, StepNotRun "because the control failed")
                        , (CountStep, StepNotRun "because the control failed")
                        ]
                    , [versionInvocation, refreshInvocation, controlInvocation]
                    )
        , testCase "leaves the count out after a scan that couldn't run" $ do
            control <- recordedScan "control-match"
            (results, _) <- runWith pinned "" (passing control (ToolEnded (ExitFailure 127) ""))
            drop 3 results @?= [(ScanStep, StepFailed ["the scan couldn't run, status 127"]), (CountStep, StepNotRun "because the scan couldn't run")]
        , testCase "keeps the control's own rule under a list that ignores the control's advisory" $ do
            control <- recordedScan "control-match"
            ignored <- recordedScan "ignored-base"
            freeze <- advisoryFixture ignoredBaseFreeze
            (results, _) <- runWithList [GuardedIgnore "HSEC-2023-0004" "xml-conduit" "a reason" [RestrictedFunction "readFloat"]] pinned freeze (passing control (ToolEnded (ExitFailure 1) ignored))
            take 3 results
                @?= [ (PinStep, StepPassed "osv-scanner 2.7.1")
                    , (RefreshStep, StepPassed "the scanner refreshed its database")
                    , (ControlStep, StepPassed "HSEC-2023-0004 in the rejecting fixture")
                    ]
        , testCase "says that the scan couldn't run with the decoder's reason for a shape that it doesn't read, and leaves the count out" $ do
            control <- recordedScan "control-match"
            refused <- withAffected [ownEntry [[introducedAt "3.0.3.1", object ["last_affected" .= ("4.22.0.0" :: Text)]]]] <$> recordedScan "ignored-base"
            freeze <- advisoryFixture ignoredBaseFreeze
            (results, _) <- runWith pinned freeze (passing control (ToolEnded (ExitFailure 1) refused))
            drop 3 results
                @?= [ (ScanStep, StepFailed ["the scan couldn't run, since the decoder can't read HSEC-2023-0007 on base: an event of the package holds last_affected"])
                    , (CountStep, StepNotRun "because the scan couldn't run")
                    ]
        ]
  where
    pinned :: ByteString
    pinned = miseFile "osv-scanner = \"2.7.1\"\n"

    passing :: ByteString -> ToolRun -> [(ScannerInvocation, ToolRun)]
    passing control scanned =
        [ (versionInvocation, ToolEnded ExitSuccess "osv-scanner version: 2.7.1\n")
        , (refreshInvocation, ToolEnded (ExitFailure 1) control)
        , (controlInvocation, ToolEnded (ExitFailure 1) control)
        , (scanInvocation, scanned)
        ]

reportTests :: TestTree
reportTests =
    testGroup
        "advisoryReport"
        [ testCase "names each step with its result, indents each finding, and exits 1 when a step failed" $
            advisoryReport
                [ (PinStep, StepPassed "osv-scanner 2.7.1")
                , (RefreshStep, StepPassed "the scanner refreshed its database")
                , (ControlStep, StepPassed "HSEC-2023-0004 in the rejecting fixture")
                , (ScanStep, StepFailed ["HSEC-2026-0018: unordered-containers 0.2.21, fixed in 0.2.21.1"])
                , (CountStep, StepPassed "105 packages for 105 pins")
                ]
                @?= Report
                    ( "pin: passed, osv-scanner 2.7.1\n"
                        <> "refresh: passed, the scanner refreshed its database\n"
                        <> "control: passed, HSEC-2023-0004 in the rejecting fixture\n"
                        <> "scan: failed\n"
                        <> "  HSEC-2026-0018: unordered-containers 0.2.21, fixed in 0.2.21.1\n"
                        <> "count: passed, 105 packages for 105 pins\n"
                    )
                    ""
                    (ExitFailure 1)
        , testCase "exits 1 when a step didn't run, and 0 only when every step passed" $
            map
                (\results -> let Report _ _ status = advisoryReport results in status)
                [ [(PinStep, StepFailed ["mise.toml pins no version of osv-scanner"]), (RefreshStep, StepNotRun "because the pin failed")]
                , [(step, StepPassed "fine") | step <- [PinStep, RefreshStep, ControlStep, ScanStep, CountStep]]
                ]
                @?= [ExitFailure 1, ExitSuccess]
        , testCase "exits 0 when every step passed, and 1 when one step didn't run and none failed" $
            map
                (\results -> let Report _ _ status = advisoryReport results in status)
                [ [(step, StepPassed "fine") | step <- [PinStep, RefreshStep, ControlStep, ScanStep, CountStep]]
                , [(step, if step == CountStep then StepNotRun "because the scan couldn't run" else StepPassed "fine") | step <- [PinStep, RefreshStep, ControlStep, ScanStep, CountStep]]
                ]
                @?= [ExitSuccess, ExitFailure 1]
        , testCase "exits 0 only when each of the five steps is present and passed" $
            map
                (\results -> let Report _ _ status = advisoryReport results in status)
                [ []
                , [(step, StepPassed "fine") | step <- [PinStep, RefreshStep, ControlStep, ScanStep]]
                , [(step, StepPassed "fine") | step <- [PinStep, RefreshStep, ControlStep, ScanStep, ScanStep]]
                , [(step, StepPassed "fine") | step <- [PinStep, RefreshStep, ControlStep, ScanStep, CountStep]]
                ]
                @?= [ExitFailure 1, ExitFailure 1, ExitFailure 1, ExitSuccess]
        , testCase "says why a step didn't run" $
            advisoryReport [(PinStep, StepFailed ["mise.toml pins no version of osv-scanner"]), (RefreshStep, StepNotRun "because the pin failed")]
                @?= Report "pin: failed\n  mise.toml pins no version of osv-scanner\nrefresh: not run, because the pin failed\n" "" (ExitFailure 1)
        ]
