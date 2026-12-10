{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The command that matches the pinned dependencies with a local copy of the published advisories, as pure steps over an abstract runner of the scanner.
The scanner is @osv-scanner@, and every scan runs with @--offline@, so no request names a dependency of the project.
The command stays out of @check@, because its verdict changes whenever a new advisory appears.
-}
module Infector.Policy.Advisories (
    AdvisoryStep (..),
    ScannerInvocation (..),
    ToolRun (..),
    StepResult (..),
    Advisory (..),
    scannerExecutable,
    scannerPinKey,
    databaseDirectory,
    databaseVariable,
    controlFreezeFile,
    controlAdvisory,
    repositoryFreezeFile,
    emptyConfiguration,
    versionInvocation,
    refreshInvocation,
    controlInvocation,
    scanInvocation,
    pinnedVersion,
    versionStep,
    refreshStep,
    controlStep,
    scanAdvisories,
    scanStep,
    freezePins,
    freezeConstraints,
    scannedPackages,
    countStep,
    runAdvisories,
    advisoryReport,
) where

import Control.Monad ((>=>))
import Data.Aeson (Key, Value (Array, Null, Object, String), decodeStrict)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (nub, sort)
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Infector.Policy.GuardedIgnores (GuardedIgnore (guardedAdvisory, guardedPackage))
import Infector.Policy.Report (Report (Report))
import System.Exit (ExitCode (ExitFailure, ExitSuccess))

-- | One step of the command, in the order in which it runs.
type AdvisoryStep :: Type
data AdvisoryStep
    = -- | @mise.toml@ pins the scanner to one exact version, and the scanner's version line names it.
      PinStep
    | -- | The scanner refreshes its local database.
      RefreshStep
    | -- | The rejecting fixture's freeze file gives the known advisory in that database.
      ControlStep
    | -- | The repository's freeze file gives no finding that the policy list leaves in, and every ignore of the list matches a finding.
      ScanStep
    | -- | The scan names a package for every pin of the freeze file.
      CountStep
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | One run of the scanner that a step asks for, with its arguments, in the repository root.
type ScannerInvocation :: Type
data ScannerInvocation = ScannerInvocation
    { invocationStep :: AdvisoryStep
    , invocationArguments :: [String]
    }
    deriving stock (Eq, Show)

-- | How a run of the scanner ended, with its standard output.
type ToolRun :: Type
data ToolRun
    = -- | The tool search path holds no scanner.
      ToolMissing
    | -- | The scanner exited with this status and printed these bytes on standard output.
      ToolEnded ExitCode ByteString
    deriving stock (Eq, Show)

-- | The result of one step.
type StepResult :: Type
data StepResult
    = -- | The step passed, with a short note of what it found.
      StepPassed Text
    | -- | The step failed, with one line for each reason or finding.
      StepFailed [Text]
    | -- | The step didn't run, with the reason.
      StepNotRun Text
    deriving stock (Eq, Show)

-- | One advisory that matched a pinned package.
type Advisory :: Type
data Advisory = Advisory
    { advisoryId :: Text
    , advisoryPackage :: Text
    , advisoryVersion :: Text
    , advisoryFixed :: [Text]
    -- ^ Every version that a @fixed@ event names for the finding's own package, in the record's order, each once, and empty when the record names none.
    }
    deriving stock (Eq, Ord, Show)

-- | The name of the scanner's executable on the tool search path.
scannerExecutable :: FilePath
scannerExecutable = "osv-scanner"

{- | The key of the scanner in the table @tools@ of @mise.toml@, the single definition of its version.
It's the registry's short name, as for the other tools.
@mise.lock@ records the full name that it resolves to, so a changed default of the registry can't pass unnoticed.
-}
scannerPinKey :: Text
scannerPinKey = "osv-scanner"

-- | The scanner's local database, relative to the repository root, below the build directory that git ignores and never in the home directory.
databaseDirectory :: FilePath
databaseDirectory = "dist-newstyle/advisories"

-- | The variable through which the adapter names the database's directory, made absolute, to every scan.
databaseVariable :: String
databaseVariable = "OSV_SCANNER_LOCAL_DB_CACHE_DIRECTORY"

-- | The rejecting fixture's freeze file, relative to the repository root, which pins a version of @xml-conduit@ with a known advisory.
controlFreezeFile :: FilePath
controlFreezeFile = "policy/fixtures/advisories/rejected/known-advisory/cabal.project.freeze"

-- | The advisory that the control must find in the rejecting fixture.
controlAdvisory :: Text
controlAdvisory = "HSEC-2023-0004"

-- | The repository's freeze file, relative to the repository root.
repositoryFreezeFile :: FilePath
repositoryFreezeFile = "cabal.project.freeze"

{- | The configuration that every scan names after @--config@: an empty file, so no configuration of the scanner decides a result.
The scanner loads an @osv-scanner.toml@ beside a scanned file by itself, and @--config@ replaces that file.
The policy list of guarded ignores is thus the one definition of an ignore.
The path exists on POSIX systems alone, which limits the command to them.
-}
emptyConfiguration :: FilePath
emptyConfiguration = "/dev/null"

{- | The query of the scanner's version, @--version@ and then @--offline@, so every run of the scanner passes @--offline@.
The scanner refuses @--offline@ before @--version@ and accepts it after.
If a later version refuses this order as well, the query fails, and so does the pin step, which runs nothing more.
The query scans nothing, so it names no configuration.
-}
versionInvocation :: ScannerInvocation
versionInvocation = ScannerInvocation PinStep ["--version", "--offline"]

{- | The refresh of the database: a scan of the rejecting fixture with @--download-offline-databases@.
The download asks for the ecosystem's whole database alone and names no package of the project.
Every scan runs as @scan source --offline --config /dev/null@, with JSON output, every package in it, and the freeze file's parser named in @--lockfile@.
-}
refreshInvocation :: ScannerInvocation
refreshInvocation = ScannerInvocation RefreshStep (scanArguments ["--download-offline-databases"] controlFreezeFile)

{- | The control: the same scan of the rejecting fixture with the refreshed database, without the download.
The fixture's directory holds an @osv-scanner.toml@ that ignores 'controlAdvisory', so every control shows that the empty configuration replaces it.
-}
controlInvocation :: ScannerInvocation
controlInvocation = ScannerInvocation ControlStep (scanArguments [] controlFreezeFile)

-- | The scan of the repository's freeze file with the empty configuration, so the policy list alone decides which findings to ignore.
scanInvocation :: ScannerInvocation
scanInvocation = ScannerInvocation ScanStep (scanArguments [] repositoryFreezeFile)

-- | The arguments of an offline scan of this freeze file with the empty configuration, with these further arguments after the configuration.
scanArguments :: [String] -> FilePath -> [String]
scanArguments further freezeFile =
    ["scan", "source", "--offline", "--config", emptyConfiguration]
        <> further
        <> ["--format", "json", "--all-packages", "--lockfile", "cabal.project.freeze:" <> freezeFile]

{- | The version that @mise.toml@ pins for the scanner, or the reason why it pins none.
The reader splits the file at line feeds and compares whole lines, with nothing stripped.
The table @tools@ starts at a line that reads exactly @[tools]@ and ends before the next line that starts with @[@.
The pin is the first line of the table that reads exactly @osv-scanner = "V"@.
@V@ is exact when it's three numbers of ASCII digits separated by two dots, and any other @V@ gives the reason that names it.
Every other spelling is no pin: other spacing, whitespace before or after the line, a comment after the value, and a carriage return.
Nor is a line in another table, a quoted key, or the full name @aqua:google/osv-scanner@ as the key.
An inline table and a table of its own are no pin either.
-}
pinnedVersion :: ByteString -> Either Text Text
pinnedVersion bytes = case mapMaybe pinOf (toolsTable (Text.lines (decodeUtf8Lenient bytes))) of
    version : _
        | exactVersion version -> Right version
        | otherwise -> Left ("mise.toml pins " <> scannerPinKey <> " to " <> version <> ", which is no exact version")
    [] -> Left ("mise.toml pins no version of " <> scannerPinKey)
  where
    toolsTable :: [Text] -> [Text]
    toolsTable remaining = case break (== "[tools]") remaining of
        (_, _ : rest) -> let (table, after) = break ("[" `Text.isPrefixOf`) rest in table <> toolsTable after
        (_, []) -> []

    pinOf :: Text -> Maybe Text
    pinOf line = do
        version <- Text.stripPrefix (scannerPinKey <> " = \"") line >>= Text.stripSuffix "\""
        if "\"" `Text.isInfixOf` version then Nothing else Just version

-- | Whether a version is exact: three numbers of ASCII digits separated by two dots, as the scanner's releases carry.
exactVersion :: Text -> Bool
exactVersion version = case Text.splitOn "." version of
    parts@[_, _, _] -> all (\part -> not (Text.null part) && Text.all isDigit part) parts
    _ -> False

{- | The pin step: the scanner's version line, the first line of its output to @--version@, must be @osv-scanner version: V@ with the pinned version.
The step splits the output at the first line feed, and that line must read exactly @osv-scanner version: V@ with an exact @V@.
Anything else, such as a carriage return, another spacing, or a version line further down, means that the output holds no version line.
A missing scanner, a failed run, and another version all fail the step, and a passed step names the version.
-}
versionStep :: Text -> ToolRun -> StepResult
versionStep _ ToolMissing = StepFailed [missingScanner]
versionStep _ (ToolEnded (ExitFailure status) _) = StepFailed [scannerName <> " --version exited with status " <> number status]
versionStep pinned (ToolEnded ExitSuccess output) = case Text.stripPrefix (scannerName <> " version: ") (fst (Text.breakOn "\n" (decodeUtf8Lenient output))) of
    Just version
        | exactVersion version && version == pinned -> StepPassed (scannerName <> " " <> version)
        | exactVersion version -> StepFailed ["the scanner's version line names " <> version <> ", but mise.toml pins " <> pinned]
    _ -> StepFailed [scannerName <> " --version printed no version line"]

-- | The line of a tool search path without the scanner.
missingScanner :: Text
missingScanner = scannerName <> " isn't on the tool search path"

-- | The scanner's name in the lines of the report.
scannerName :: Text
scannerName = Text.pack scannerExecutable

-- | A number in decimal.
number :: Int -> Text
number = Text.pack . show

-- | The refresh step passes when the scanner exits with status 0 or 1, the statuses of a completed scan, and fails with the status otherwise.
refreshStep :: ToolRun -> StepResult
refreshStep ToolMissing = StepFailed [missingScanner]
refreshStep (ToolEnded status _)
    | statusNumber status `elem` [0, 1] = StepPassed "the scanner refreshed its database"
    | otherwise = StepFailed ["the refresh exited with status " <> number (statusNumber status)]

-- | The status of a run as a number, 0 for success.
statusNumber :: ExitCode -> Int
statusNumber ExitSuccess = 0
statusNumber (ExitFailure status) = status

{- | The control step passes only when the scan of the rejecting fixture exits with status 1 and its JSON names the control's advisory.
Otherwise nobody can trust the database, and the step says so.
The step reads the JSON through 'scanAdvisories', so JSON that the decoder refuses fails it, even when its text holds the advisory's id.
The advisory may sit on any package of the scan.
-}
controlStep :: ToolRun -> StepResult
controlStep ToolMissing = StepFailed [missingScanner]
controlStep (ToolEnded status output)
    | statusNumber status /= 1 = untrusted ("the control exited with status " <> number (statusNumber status) <> ", not 1")
    | otherwise = case scanAdvisories output of
        Left reason -> untrusted ("the control couldn't run, since " <> reason)
        Right advisories
            | any ((== controlAdvisory) . advisoryId) advisories -> StepPassed (controlAdvisory <> " in the rejecting fixture")
            | otherwise -> untrusted ("the control found no " <> controlAdvisory)
  where
    untrusted :: Text -> StepResult
    untrusted reason = StepFailed [reason <> ", so the database can't be trusted"]

{- | The advisories that the scanner's JSON names, each with its package and the version pinned, in ascending order.
The ids come from @.results[].packages[].vulnerabilities[].id@.
Findings equal in every field count once, even when the JSON lists them more than once.
A package without @vulnerabilities@, or with @null@ there, has no finding.
The decoder refuses a finding without @affected@, or with @null@ there, as one that no entry names.

The fixed releases of a finding quantify over every entry of the record's @affected@ whose package is the finding's own, the same name in the same ecosystem.
Names and ecosystems compare as exact strings, case included.
They hold every version that a @fixed@ event names in any range of such an entry, in the record's order, each once.
The entries of other packages have no say, whatever they hold.
The command compares no versions, so a fixed release below the pinned version, on another line of releases, still counts.

The decoder refuses a finding whose own entries hold a shape that it doesn't read, with a reason that names the advisory, the package, and the shape.
It refuses a finding that no entry of @affected@ names, an own entry without a range, and a range of an own entry without an event.
It refuses an event of such a range unless the event is an object with the one member @introduced@ or @fixed@ and a string value.
The reason for an event names the members that it holds, such as @last_affected@ or @limit@.
JSON that doesn't decode gives the reason @its JSON doesn't decode@.
When the decoder refuses two or more findings, it gives the reason of the first refused finding in the JSON's order.

A count of the extracted public Hackage database at the time of the rule found 41 records with 50 @affected@ entries, and the rule changed no verdict then.
Each entry held one range of the type @ECOSYSTEM@, whose events were @introduced@ alone or @introduced@ and then @fixed@.
No record named a package twice, and none held @last_affected@ or @limit@.
-}
scanAdvisories :: ByteString -> Either Text [Advisory]
scanAdvisories bytes = do
    packages <- decoded (decodeStrict bytes >>= packageValues)
    findings <- concat <$> traverse packageAdvisories packages
    pure (nub (sort findings))

-- | A part of the JSON that must be there, or the reason for JSON that doesn't decode.
decoded :: Maybe a -> Either Text a
decoded = maybe (Left "its JSON doesn't decode") Right

-- | The values of @.results[].packages[]@ in order, or nothing for JSON without that shape.
packageValues :: Value -> Maybe [Value]
packageValues scan = do
    results <- member "results" scan >>= array
    concat <$> traverse (member "packages" >=> array) results

-- | The findings on one scanned package, in the JSON's order, or the reason of the first refusal.
packageAdvisories :: Value -> Either Text [Advisory]
packageAdvisories package = do
    identity <- decoded (member "package" package)
    name <- decoded (member "name" identity >>= string)
    version <- decoded (member "version" identity >>= string)
    ecosystem <- decoded (member "ecosystem" identity >>= string)
    vulnerabilities <- decoded (optionalArray "vulnerabilities" package)
    traverse (findingOf ecosystem name version) vulnerabilities

-- | The finding of one record on a package of this ecosystem, name, and version, or the reason why the decoder refuses it.
findingOf :: Text -> Text -> Text -> Value -> Either Text Advisory
findingOf ecosystem name version vulnerability = do
    identifier <- decoded (member "id" vulnerability >>= string)
    affected <- decoded (optionalArray "affected" vulnerability)
    first (\shape -> "the decoder can't read " <> identifier <> " on " <> name <> ": " <> shape) $ do
        releases <- case filter own affected of
            [] -> Left "no affected entry names the package"
            entries -> concat <$> traverse entryReleases entries
        pure (Advisory identifier name version (nub releases))
  where
    own :: Value -> Bool
    own entry = all (\(key, expected) -> (member "package" entry >>= member key >>= string) == Just expected) [("name", name), ("ecosystem", ecosystem)]

-- | The fixed releases of an entry of the finding's own package in order, or the shape that the decoder doesn't read.
entryReleases :: Value -> Either Text [Text]
entryReleases entry = case fromMaybe [] (member "ranges" entry >>= array) of
    [] -> Left "an affected entry of the package holds no range"
    ranges -> concat <$> traverse rangeReleases ranges
  where
    rangeReleases :: Value -> Either Text [Text]
    rangeReleases range = case fromMaybe [] (member "events" range >>= array) of
        [] -> Left "a range of the package holds no event"
        events -> catMaybes <$> traverse eventRelease events

-- | The release that an event names as fixed, nothing for an event that introduces, or the shape that the decoder doesn't read.
eventRelease :: Value -> Either Text (Maybe Text)
eventRelease (Object fields) = case sort (map Key.toText (KeyMap.keys fields)) of
    [] -> Left "an event of the package holds no member"
    [key]
        | key `elem` ["introduced", "fixed"] -> case KeyMap.lookup (Key.fromText key) fields >>= string of
            Just release -> Right (if key == "fixed" then Just release else Nothing)
            Nothing -> Left ("an event of the package holds " <> key <> " with a value that isn't a string")
        | otherwise -> Left ("an event of the package holds " <> key)
    keys -> Left ("an event of the package holds several members: " <> Text.intercalate ", " keys)
eventRelease _ = Left "an event of the package isn't an object"

-- | A member of an object, or nothing for another value or a missing member.
member :: Key -> Value -> Maybe Value
member key (Object fields) = KeyMap.lookup key fields
member _ _ = Nothing

-- | The elements of an array, or nothing for another value.
array :: Value -> Maybe [Value]
array (Array values) = Just (toList values)
array _ = Nothing

-- | The text of a string, or nothing for another value.
string :: Value -> Maybe Text
string (String text) = Just text
string _ = Nothing

-- | The elements of an array member, none for a missing member or @null@, or nothing for another value.
optionalArray :: Key -> Value -> Maybe [Value]
optionalArray key value = case member key value of
    Nothing -> Just []
    Just Null -> Just []
    Just present -> array present

{- | The scan step under a list of guarded ignores, which decides from the findings of the scanner's JSON and not from its status alone.
Status 0 or 1 makes the step read the JSON, and any other status means that the scan couldn't run.
JSON that 'scanAdvisories' refuses means the same, and the line reads @the scan couldn't run, since @ and its reason.
The status and the findings must agree, so status 0 with a finding fails, and so does status 1 without one.

A finding counts as ignored only if an ignore of the list names its advisory and its package, and the finding has no fixed release for its own package.
The advisory and the package compare as exact strings, case included.
The step passes when the list ignores every finding and every ignore matches a finding, and its note names each ignored finding with its package and version.
It reads @no advisory matches@ without one, and @only ignored advisories match: @ and the findings otherwise.
Otherwise it fails with one line for each finding outside the list and then for each ignore that matches no finding.
Last comes a line for each ignore whose finding has a fixed release.
A finding outside the list names the advisory's id, its package, and the version.
It ends in @no fixed version@ without a fixed release, and otherwise in @fixed in A@, or @fixed in A, B@ for two or more, in the order of 'advisoryFixed'.
An ignore whose finding has fixed releases names them the same way, after @has a fixed release, @ or @has fixed releases, @.
-}
scanStep :: [GuardedIgnore] -> ToolRun -> StepResult
scanStep ignores run = case readScan run of
    ScannerMissing -> StepFailed [missingScanner]
    ScanNotRun reason -> StepFailed ["the scan couldn't run, " <> reason]
    ScanRead 0 (_ : _) -> StepFailed ["the scan exited with status 0, but its JSON names an advisory"]
    ScanRead 1 [] -> StepFailed ["the scan exited with status 1, but its JSON names no advisory"]
    ScanRead _ advisories -> case outside <> unmatched <> fixedIgnores of
        []
            | null advisories -> StepPassed "no advisory matches"
            | otherwise -> StepPassed ("only ignored advisories match: " <> Text.intercalate ", " [advisoryId advisory <> " on " <> pinText advisory | advisory <- advisories])
        reasons -> StepFailed reasons
      where
        outside :: [Text]
        outside = [advisoryId advisory <> ": " <> pinText advisory <> ", " <> fixedText (advisoryFixed advisory) | advisory <- advisories, not (any (`covers` advisory) ignores)]

        unmatched :: [Text]
        unmatched = [ignoreText ignore <> ", but the scan finds no such advisory" | ignore <- ignores, not (any (ignore `covers`) advisories)]

        fixedIgnores :: [Text]
        fixedIgnores =
            [ ignoreText ignore <> ", but " <> pinText advisory <> " " <> releasesText (advisoryFixed advisory)
            | ignore <- ignores
            , advisory <- advisories
            , ignore `covers` advisory
            , not (null (advisoryFixed advisory))
            ]
  where
    covers :: GuardedIgnore -> Advisory -> Bool
    covers ignore advisory = guardedAdvisory ignore == advisoryId advisory && guardedPackage ignore == advisoryPackage advisory

    pinText :: Advisory -> Text
    pinText advisory = advisoryPackage advisory <> " " <> advisoryVersion advisory

    ignoreText :: GuardedIgnore -> Text
    ignoreText ignore = "the policy list ignores " <> guardedAdvisory ignore <> " on " <> guardedPackage ignore

    fixedText :: [Text] -> Text
    fixedText [] = "no fixed version"
    fixedText releases = "fixed in " <> Text.intercalate ", " releases

    releasesText :: [Text] -> Text
    releasesText [release] = "has a fixed release, " <> release
    releasesText releases = "has fixed releases, " <> Text.intercalate ", " releases

-- | How the run of a scan reads.
type ScanReading :: Type
data ScanReading
    = -- | The tool search path holds no scanner.
      ScannerMissing
    | -- | The scan couldn't run, with the words after @couldn't run, @.
      ScanNotRun Text
    | -- | The scan ran with this status, 0 or 1, and its JSON names these findings.
      ScanRead Int [Advisory]

-- | The reading of a scan's run, where a status other than 0 or 1, or JSON that 'scanAdvisories' refuses, means that the scan couldn't run.
readScan :: ToolRun -> ScanReading
readScan ToolMissing = ScannerMissing
readScan (ToolEnded status output)
    | code `notElem` [0, 1] = ScanNotRun ("status " <> number code)
    | otherwise = either (ScanNotRun . ("since " <>)) (ScanRead code) (scanAdvisories output)
  where
    code :: Int
    code = statusNumber status

{- | The number of pins in a freeze file, which the scanner's extractor reads line by line.
A pin is a word @any.@ with the package's name, followed by a word @==@ with the version.
-}
freezePins :: ByteString -> Int
freezePins = sum . map linePins . Text.lines . decodeUtf8Lenient
  where
    linePins :: Text -> Int
    linePins line = let tokens = Text.words line in length (filter pin (zip tokens (drop 1 tokens)))

    pin :: (Text, Text) -> Bool
    pin (name, version) = nonEmptyAfter "any." name && nonEmptyAfter "==" version

    nonEmptyAfter :: Text -> Text -> Bool
    nonEmptyAfter prefix token = maybe False (not . Text.null) (Text.stripPrefix prefix token)

{- | The name and version of each pin of a freeze file, in the file's order.
A pin is a word @any.@ with the package's name, followed by a word @==@ with the version, whose separating comma it drops.
-}
freezeConstraints :: ByteString -> [(Text, Text)]
freezeConstraints = concatMap linePins . Text.lines . decodeUtf8Lenient
  where
    linePins :: Text -> [(Text, Text)]
    linePins line = let tokens = Text.words line in mapMaybe pin (zip tokens (drop 1 tokens))

    pin :: (Text, Text) -> Maybe (Text, Text)
    pin (name, version) = (,) <$> after "any." name <*> after "==" (Text.dropWhileEnd (== ',') version)

    after :: Text -> Text -> Maybe Text
    after prefix token = Text.stripPrefix prefix token >>= \rest -> if Text.null rest then Nothing else Just rest

-- | The number of packages that the scanner's JSON lists in @.results[].packages[]@, or nothing for JSON that doesn't decode.
scannedPackages :: ByteString -> Maybe Int
scannedPackages bytes = length <$> (decodeStrict bytes >>= packageValues)

{- | The count step: the scan must list a package for every pin of the freeze file, so a line that the extractor skipped can't hide a package.
A passed step reads @N packages for N pins@, with @1 package for 1 pin@ for one.
The step fails when the packages and the pins differ in either direction, so more packages than pins fail it as well.
It takes the freeze file's bytes and the scan's run.
-}
countStep :: ByteString -> ToolRun -> StepResult
countStep _ ToolMissing = StepFailed [missingScanner]
countStep freeze (ToolEnded _ output) = case scannedPackages output of
    Nothing -> StepFailed ["the scan's JSON doesn't decode"]
    Just packages
        | packages == pins -> StepPassed (counted packages "package" <> " for " <> counted pins "pin")
        | otherwise -> StepFailed ["the scan lists " <> counted packages "package" <> ", but the freeze file pins " <> number pins]
  where
    pins :: Int
    pins = freezePins freeze

    counted :: Int -> Text -> Text
    counted count noun = number count <> " " <> noun <> (if count == 1 then "" else "s")

{- | Runs the steps in order with this runner of the scanner, given the bytes of @mise.toml@ and of the repository's freeze file.

A failed pin runs nothing more, since the scanner on the search path could be another version, and every later step doesn't run.
A failed refresh still runs the control, which decides whether to trust the database.
A failed control runs neither the scan nor the count, since a scan with an untrusted database proves nothing.
A scan that couldn't run leaves the count out, and otherwise the count runs.
The list of guarded ignores applies to the repository's scan alone, and the control keeps its own rule.
-}
runAdvisories :: (Monad m) => [GuardedIgnore] -> (ScannerInvocation -> m ToolRun) -> ByteString -> ByteString -> m [(AdvisoryStep, StepResult)]
runAdvisories ignores runner mise freeze = case pinnedVersion mise of
    Left reason -> pure ((PinStep, StepFailed [reason]) : notRun "because the pin failed" [RefreshStep ..])
    Right pinned -> do
        pin <- versionStep pinned <$> runner versionInvocation
        ((PinStep, pin) :) <$> if passed pin then afterPin else pure (notRun "because the pin failed" [RefreshStep ..])
  where
    afterPin = do
        refresh <- refreshStep <$> runner refreshInvocation
        control <- controlStep <$> runner controlInvocation
        ([(RefreshStep, refresh), (ControlStep, control)] <>) <$> if passed control then scanAndCount else pure (notRun "because the control failed" [ScanStep, CountStep])

    scanAndCount = do
        scanned <- runner scanInvocation
        pure [(ScanStep, scanStep ignores scanned), (CountStep, countAfter scanned)]

    countAfter :: ToolRun -> StepResult
    countAfter scanned = case readScan scanned of
        ScanRead _ _ -> countStep freeze scanned
        _ -> StepNotRun "because the scan couldn't run"

    notRun :: Text -> [AdvisoryStep] -> [(AdvisoryStep, StepResult)]
    notRun reason steps = [(step, StepNotRun reason) | step <- steps]

-- | Whether a step passed.
passed :: StepResult -> Bool
passed (StepPassed _) = True
passed _ = False

{- | The report: one line for each step in order, with its name and result, and an indented line for each reason or finding of a failed step.
After the step's name, a passed step reads @: passed, @ and its note, a failed one @: failed@, and a step that didn't run @: not run, @ and the reason.
The status is 0 only when each of the five steps is present and passed.
It's 1 otherwise, also when a step didn't run or the list lacks a step, so a report without a step can't pass in silence.
-}
advisoryReport :: [(AdvisoryStep, StepResult)] -> Report
advisoryReport results = Report (foldMap stepLines results) "" (if all (passed . snd) results && all (`elem` map fst results) [minBound .. maxBound] then ExitSuccess else ExitFailure 1)
  where
    stepLines :: (AdvisoryStep, StepResult) -> Text
    stepLines (step, result) =
        stepName step <> case result of
            StepPassed note -> ": passed, " <> note <> "\n"
            StepFailed reasons -> ": failed\n" <> foldMap (\reason -> "  " <> reason <> "\n") reasons
            StepNotRun reason -> ": not run, " <> reason <> "\n"

-- | The name of a step in the report.
stepName :: AdvisoryStep -> Text
stepName PinStep = "pin"
stepName RefreshStep = "refresh"
stepName ControlStep = "control"
stepName ScanStep = "scan"
stepName CountStep = "count"
