{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The decisions of @infector run@ between its command line and its report, each a pure function of what the adapters read.
Each decision gives its result or the 'CampaignFailure' that stops the campaign.
When more than one failure applies to one decision, the decision names one of them, and which one stays unspecified unless its own documentation fixes an order.
-}
module Infector.Core.Campaign (
    packageDescriptionFile,
    packageShape,
    buildOutcome,
    suiteSetups,
    decodedCaptures,
    CanonicalSuite (..),
    CanonicalCapture (..),
    canonicalSuiteSetups,
    campaignMutants,
    BaselineRun (..),
    baselineReach,
    campaignReport,
) where

import Control.Monad (foldM, when)
import Data.ByteString (ByteString)
import Data.Foldable (toList, traverse_)
import Data.Kind (Type)
import Data.List (isPrefixOf, isSuffixOf, nub, sort, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (LocalTestSuite (LocalTestSuite, suiteId))
import Infector.Core.CampaignFailure (
    CampaignFailure (
        AmbiguousPackageDescriptions,
        BaselineFailedIn,
        BuildFailedWithStatus,
        CabalDidNotStart,
        CabalKilledBy,
        CaptureFailed,
        CaptureWithoutSuite,
        ConflictingMutantId,
        DisagreeingManifests,
        DuplicateCaptures,
        MissingManifests,
        MissingPackageDescription,
        MixedPluginBuilds,
        ModuleInternalError,
        PackageWithoutTestSuite,
        PlanWithoutLocalTestSuite,
        SharedSuiteExecutable,
        SuiteWithoutCapture,
        SuiteWithoutExecutable,
        UndecodableCapture,
        UnknownTracedMutant,
        UnreadablePackage,
        UnresolvableCapture
    ),
 )
import Infector.Core.CaptureFile (
    CaptureFile (captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory),
    CaptureFileFailure,
 )
import Infector.Core.CaptureProtocol (Salt, Snapshot)
import Infector.Core.EnvironmentChange (Resolution (resolvedChanges, resolvedEnvironment), resolveObservation)
import Infector.Core.MutableSources (ComponentSources, packageContents)
import Infector.Core.Report (Report (Report), ReportedMutant (ReportedMutant), SuiteRecord (SuiteRecord))
import Infector.Core.Result (MutantStatus)
import Infector.Core.SuiteRun (
    ProcessEnding (ExitedWith, KilledBy),
    SuiteSetup (SuiteSetup, setupArguments, setupChanges, setupEnvironment, setupExecutable, setupWorkingDirectory),
 )
import Infector.Core.Workspace (BaselineOutputPaths (baselineOutputStandardError, baselineOutputStandardOutput))
import Infector.Protocol.Digest (Digest)
import Infector.Protocol.Manifest (
    Instrumentation (instrumentationMutants),
    Manifest (manifestOutcome, manifestPlugin, manifestSession, manifestSource),
    ModuleOutcome (Instrumented, InternalError),
    MutantRecord,
    SourceFile (sourceFileHash, sourceFilePath),
    mutantRecordId,
 )
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, parseMutantId)
import Infector.Protocol.Session (Session, SessionDigest, encodeSession, mutableSourcePath, sessionDigest, sessionMutableFiles)

{- | The one package description of the project root, given the names of the root's regular files.
Exactly one name must end in @.cabal@ and start with a character other than @.@.
cabal 3.16 finds no package in a name that starts with @.@, such as @.cabal@ itself, so such a name never counts.
No such name fails with @MissingPackageDescription@, and more than one fails with @AmbiguousPackageDescriptions@ and their names in ascending order.
-}
packageDescriptionFile :: [FilePath] -> Either CampaignFailure FilePath
packageDescriptionFile names = case sort [name | name <- names, ".cabal" `isSuffixOf` name, not ("." `isPrefixOf` name)] of
    [] -> Left MissingPackageDescription
    [name] -> Right name
    several -> Left (AmbiguousPackageDescriptions several)

{- | The test suites and the component sources of the package description at this path with these bytes, from one parse of the description.
The names of the test suites follow the order of the description, and the components equal what @componentSources@ gives for the bytes.
A package without a test suite fails with @PackageWithoutTestSuite@ before cabal starts.
A description that Cabal-syntax can't read fails with @UnreadablePackage@.
-}
packageShape :: FilePath -> ByteString -> Either CampaignFailure (NonEmpty Text, [ComponentSources])
packageShape path bytes = case packageContents bytes of
    Left failure -> Left (UnreadablePackage path failure)
    Right (names, components) -> maybe (Left (PackageWithoutTestSuite path)) (\suites -> Right (suites, components)) (nonEmpty names)

{- | Whether the campaign goes on after the build, given how cabal ended, or nothing when cabal didn't start, and the lines of the failure markers in the capture directory.
A marker fails with @CaptureFailed@ and the markers' lines in ascending order, whatever cabal's ending was.
Otherwise cabal that didn't start fails with @CabalDidNotStart@, and a status other than 0 fails with @BuildFailedWithStatus@, the status 4.
A signal fails with @CabalKilledBy@, the status 5, since the signal ended cabal before cabal reported a result of the build.
Otherwise the campaign goes on.
-}
buildOutcome :: Maybe ProcessEnding -> [Text] -> Either CampaignFailure ()
buildOutcome ending markerLines
    | not (null markerLines) = Left (CaptureFailed (sort markerLines))
    | otherwise = case ending of
        Nothing -> Left CabalDidNotStart
        Just (ExitedWith 0) -> Right ()
        Just (ExitedWith status) -> Left (BuildFailedWithStatus status)
        Just (KilledBy signal) -> Left (CabalKilledBy signal)

{- | Each local test suite with its capture.
The decision takes the separator, the salt, the snapshot, the plan's local test suites, and each capture file's path with its capture or its decoding failure.

A plan without a local test suite fails with @PlanWithoutLocalTestSuite@ before any capture counts, since a campaign without a suite has nothing to run.
A capture that doesn't decode fails with @UndecodableCapture@ and its path.
Each local test suite needs the one capture whose @executable@ equals the suite's @bin-file@ as text.
A suite without a @bin-file@ fails with @SuiteWithoutExecutable@, and a suite without a capture fails with @SuiteWithoutCapture@.
More than one suite with one @bin-file@ fails with @SharedSuiteExecutable@, the executable, and the suites' ids in ascending order, since one capture can't set up two suites.
A capture of an executable that no suite has fails with @CaptureWithoutSuite@ and its path.
More than one capture of one executable fails with @DuplicateCaptures@, the executable, and their paths in ascending order.
A capture that doesn't resolve with the salt and the snapshot fails with @UnresolvableCapture@ and its path.

The result maps each suite's id to its setup: its @bin-file@ as the executable, the captured arguments and working directory, the resolved environment, and the changes.
No failure holds a value of the environment.
-}
suiteSetups :: Char -> Salt -> Snapshot -> [LocalTestSuite] -> [(FilePath, Either CaptureFileFailure CaptureFile)] -> Either CampaignFailure (Map Text SuiteSetup)
suiteSetups separator salt snapshot suites files = do
    when (null suites) (Left PlanWithoutLocalTestSuite)
    captures <- traverse decoded (sortOn fst files)
    let byExecutable :: Map FilePath [(FilePath, CaptureFile)]
        byExecutable = Map.fromListWith (flip (<>)) [(Text.unpack (captureExecutable capture), [entry]) | entry@(_, capture) <- captures]
    case [(executable, map fst entries) | (executable, entries@(_ : _ : _)) <- Map.toAscList byExecutable] of
        (executable, paths) : _ -> Left (DuplicateCaptures executable paths)
        [] -> Right ()
    let suitesByExecutable :: Map FilePath [Text]
        suitesByExecutable = Map.fromListWith (flip (<>)) [(binFile, [suite]) | LocalTestSuite suite (Just binFile) _ <- sortOn suiteId suites]
    case [(executable, sharing) | (executable, sharing@(_ : _ : _)) <- Map.toAscList suitesByExecutable] of
        (executable, sharing) : _ -> Left (SharedSuiteExecutable executable sharing)
        [] -> Right ()
    matched <- traverse (matchedWith byExecutable) (sortOn suiteId suites)
    let executables :: Set FilePath
        executables = Set.fromList [executable | (_, executable, _) <- matched]
    case [path | (path, capture) <- captures, Text.unpack (captureExecutable capture) `Set.notMember` executables] of
        path : _ -> Left (CaptureWithoutSuite path)
        [] -> Right ()
    Map.fromList <$> traverse resolved matched
  where
    decoded :: (FilePath, Either CaptureFileFailure CaptureFile) -> Either CampaignFailure (FilePath, CaptureFile)
    decoded (path, result) = either (Left . UndecodableCapture path) (Right . (path,)) result

    matchedWith :: Map FilePath [(FilePath, CaptureFile)] -> LocalTestSuite -> Either CampaignFailure (Text, FilePath, (FilePath, CaptureFile))
    matchedWith byExecutable (LocalTestSuite suite executable _) = case executable of
        Nothing -> Left (SuiteWithoutExecutable suite)
        Just binFile -> case Map.lookup binFile byExecutable of
            Just (entry : _) -> Right (suite, binFile, entry)
            _ -> Left (SuiteWithoutCapture suite)

    resolved :: (Text, FilePath, (FilePath, CaptureFile)) -> Either CampaignFailure (Text, SuiteSetup)
    resolved (suite, binFile, (path, capture)) = case resolveObservation separator salt snapshot (captureRun capture) (captureObservation capture) of
        Left failure -> Left (UnresolvableCapture path failure)
        Right resolution ->
            Right
                ( suite
                , SuiteSetup
                    { setupExecutable = binFile
                    , setupArguments = map Text.unpack (captureArguments capture)
                    , setupWorkingDirectory = Text.unpack (captureWorkingDirectory capture)
                    , setupEnvironment = resolvedEnvironment resolution
                    , setupChanges = resolvedChanges resolution
                    }
                )

{- | The decoded captures in ascending order of their paths, which the matching of suites and captures needs before it asks for any canonical path.
A plan without a local test suite fails with @PlanWithoutLocalTestSuite@ before any capture counts, since a campaign without a suite has nothing to run.
A capture that doesn't decode fails with @UndecodableCapture@ and its path, the first in ascending order.
-}
decodedCaptures :: [LocalTestSuite] -> [(FilePath, Either CaptureFileFailure CaptureFile)] -> Either CampaignFailure [(FilePath, CaptureFile)]
decodedCaptures suites files = do
    when (null suites) (Left PlanWithoutLocalTestSuite)
    traverse (\(path, result) -> either (Left . UndecodableCapture path) (Right . (path,)) result) (sortOn fst files)

-- | A local test suite with the canonical path of its @bin-file@, or nothing for a suite without a @bin-file@.
type CanonicalSuite :: Type
data CanonicalSuite = CanonicalSuite
    { canonicalSuiteId :: Text
    , canonicalBinFile :: Maybe FilePath
    }
    deriving stock (Eq, Show)

-- | A decoded capture with the path of its file and the canonical path of the executable that cabal started.
type CanonicalCapture :: Type
data CanonicalCapture = CanonicalCapture
    { canonicalCapturePath :: FilePath
    , canonicalCapture :: CaptureFile
    , canonicalCaptureExecutable :: FilePath
    }

{- | Each local test suite with its capture, matched by the canonical path of the file that both name.
The decision takes the separator, the salt, the snapshot, each suite with its canonical @bin-file@, and each decoded capture with its canonical executable.
A capture belongs to the suite whose @bin-file@ names the same file, whatever the spelling of either path.

The failures keep their order.
A plan without a local test suite fails with @PlanWithoutLocalTestSuite@.
More than one capture of one canonical executable fails with @DuplicateCaptures@, the canonical path, and the captures' paths in ascending order.
More than one suite with one canonical @bin-file@ fails with @SharedSuiteExecutable@, the canonical path, and the suites' ids in ascending order.
In ascending order of the suites' ids, a suite without a @bin-file@ fails with @SuiteWithoutExecutable@, and a suite without a capture fails with @SuiteWithoutCapture@.
A capture whose executable names no suite's file fails with @CaptureWithoutSuite@ and its path, the first in ascending order.
A capture that doesn't resolve with the salt and the snapshot fails with @UnresolvableCapture@ and its path.

The result maps each suite's id to its setup.
The setup's executable is the capture's executable as cabal spelled it, so a suite gets the same first argument as under plain cabal.
The setup also holds the captured arguments and working directory, the resolved environment, and the changes.
No failure holds a value of the environment.
-}
canonicalSuiteSetups :: Char -> Salt -> Snapshot -> [CanonicalSuite] -> [CanonicalCapture] -> Either CampaignFailure (Map Text SuiteSetup)
canonicalSuiteSetups separator salt snapshot suites captures = do
    when (null suites) (Left PlanWithoutLocalTestSuite)
    byExecutable <- Map.traverseWithKey oneCapture (Map.fromListWith (flip (<>)) [(canonicalCaptureExecutable capture, capture :| []) | capture <- capturesInOrder])
    traverse_ (uncurry oneSuite) (Map.toAscList (Map.fromListWith (flip (<>)) [(binFile, canonicalSuiteId suite :| []) | suite <- suitesInOrder, Just binFile <- [canonicalBinFile suite]]))
    matched <- traverse (matchedWith byExecutable) suitesInOrder
    let suiteFiles :: Set FilePath
        suiteFiles = Set.fromList [binFile | (_, binFile, _) <- matched]
    case [canonicalCapturePath capture | capture <- capturesInOrder, canonicalCaptureExecutable capture `Set.notMember` suiteFiles] of
        path : _ -> Left (CaptureWithoutSuite path)
        [] -> Right ()
    Map.fromList <$> traverse resolved matched
  where
    capturesInOrder :: [CanonicalCapture]
    capturesInOrder = sortOn canonicalCapturePath captures

    suitesInOrder :: [CanonicalSuite]
    suitesInOrder = sortOn canonicalSuiteId suites

    -- The one capture of a canonical executable, where more than one are duplicates in ascending order of their paths.
    oneCapture :: FilePath -> NonEmpty CanonicalCapture -> Either CampaignFailure CanonicalCapture
    oneCapture executable group = case group of
        capture :| [] -> Right capture
        _ -> Left (DuplicateCaptures executable (map canonicalCapturePath (toList group)))

    -- The one suite of a canonical bin-file, where more than one share it in ascending order of their ids.
    oneSuite :: FilePath -> NonEmpty Text -> Either CampaignFailure ()
    oneSuite binFile group = case group of
        _ :| [] -> Right ()
        _ -> Left (SharedSuiteExecutable binFile (toList group))

    matchedWith :: Map FilePath CanonicalCapture -> CanonicalSuite -> Either CampaignFailure (Text, FilePath, CanonicalCapture)
    matchedWith byExecutable (CanonicalSuite suite binFile) = case binFile of
        Nothing -> Left (SuiteWithoutExecutable suite)
        Just file -> maybe (Left (SuiteWithoutCapture suite)) (Right . (suite,file,)) (Map.lookup file byExecutable)

    resolved :: (Text, FilePath, CanonicalCapture) -> Either CampaignFailure (Text, SuiteSetup)
    resolved (suite, _, CanonicalCapture path capture _) = case resolveObservation separator salt snapshot (captureRun capture) (captureObservation capture) of
        Left failure -> Left (UnresolvableCapture path failure)
        Right resolution ->
            Right
                ( suite
                , SuiteSetup
                    { setupExecutable = Text.unpack (captureExecutable capture)
                    , setupArguments = map Text.unpack (captureArguments capture)
                    , setupWorkingDirectory = Text.unpack (captureWorkingDirectory capture)
                    , setupEnvironment = resolvedEnvironment resolution
                    , setupChanges = resolvedChanges resolution
                    }
                )

{- | The mutants of each mutable file.
The decision takes the session, the current hash of each mutable file, and each manifest file's path with its manifest.
A manifest file comes with nothing when the program can't use it, because the interpreter can't read it or it doesn't decode.

A manifest is current when it decodes and its session digest is the session's.
Its source path must also be a mutable file, and its source hash must be that file's current hash.
The decision ignores every other manifest, so a manifest file without a manifest never fails a campaign in which every mutable file has a current manifest.
A mutable file without a current manifest fails with @MissingManifests@.
That failure names each such file with the manifests that were stale for it and names every manifest file without a manifest, all in ascending order.
A mutable file without a current hash has no current manifest.

A current manifest with the outcome @internal-error@ fails with @ModuleInternalError@ and the module's detail.
Current manifests from different builds of the plugin fail with @MixedPluginBuilds@ and their paths in ascending order.
The current manifests of one file must agree on their outcome, and they then count once, or else they fail with @DisagreeingManifests@.
The result keys the mutants by their ids: equal records with one id count once, and different records with one id fail with @ConflictingMutantId@.

The result maps each mutable file's source path to its mutants by id, a file without mutants included.
One map keyed by id over all files holds every record with its file, so two different records with one id conflict also when they come from two files.
Only a collision of the 64-bit digest can give two files one id, and that case takes the same code as the tested case of one file.
-}
campaignMutants :: Session -> Map SourcePath Digest -> [(FilePath, Maybe Manifest)] -> Either CampaignFailure (Map SourcePath (Map MutantId MutantRecord))
campaignMutants campaignSession hashes files = do
    case nonEmpty [(file, sort (Map.findWithDefault [] file stale)) | file <- Set.toAscList mutable, file `Map.notMember` current] of
        Just missing -> Left (MissingManifests missing (sort [path | (path, Nothing) <- files]))
        Nothing -> Right ()
    let currentManifests = sortOn fst (concat (Map.elems current))
    case nub (map (manifestPlugin . snd) currentManifests) of
        _ : _ : _ -> Left (MixedPluginBuilds (map fst currentManifests))
        _ -> Right ()
    outcomes <- Map.traverseWithKey agreedOutcome current
    records <- Map.traverseWithKey recordsOf outcomes
    byId <- foldM withRecord Map.empty [(mutantRecordId file record, (file, record)) | (file, fileRecords) <- Map.toAscList records, record <- fileRecords]
    Right (Map.union (Map.fromListWith Map.union [(file, Map.singleton mutant record) | (mutant, (file, record)) <- Map.toList byId]) (Map.fromSet (const Map.empty) mutable))
  where
    digest :: SessionDigest
    digest = sessionDigest (encodeSession campaignSession)

    mutable :: Set SourcePath
    mutable = Set.fromList (mapMaybe (mutableSourcePath campaignSession) (Set.toList (sessionMutableFiles campaignSession)))

    -- The decoded manifests of mutable files by their source paths, each with its path.
    decoded :: [(SourcePath, (FilePath, Manifest))]
    decoded = [(sourceFilePath (manifestSource manifest), (path, manifest)) | (path, Just manifest) <- files, sourceFilePath (manifestSource manifest) `Set.member` mutable]

    isCurrent :: Manifest -> Bool
    isCurrent manifest = manifestSession manifest == digest && Map.lookup (sourceFilePath (manifestSource manifest)) hashes == Just (sourceFileHash (manifestSource manifest))

    current :: Map SourcePath [(FilePath, Manifest)]
    current = Map.fromListWith (<>) [(file, [entry]) | (file, entry@(_, manifest)) <- decoded, isCurrent manifest]

    stale :: Map SourcePath [FilePath]
    stale = Map.fromListWith (<>) [(file, [path]) | (file, (path, manifest)) <- decoded, not (isCurrent manifest)]

    -- The one outcome of a file's current manifests, which must agree on it.
    agreedOutcome :: SourcePath -> [(FilePath, Manifest)] -> Either CampaignFailure ModuleOutcome
    agreedOutcome file entries = case nub (map (manifestOutcome . snd) entries) of
        [outcome] -> Right outcome
        _ -> Left (DisagreeingManifests file (sort (map fst entries)))

    recordsOf :: SourcePath -> ModuleOutcome -> Either CampaignFailure [MutantRecord]
    recordsOf file outcome = case outcome of
        Instrumented instrumentation -> Right (instrumentationMutants instrumentation)
        InternalError detail -> Left (ModuleInternalError file detail)

    -- Adds a record with its file under its id, where an equal entry counts once and a different one conflicts.
    withRecord :: Map MutantId (SourcePath, MutantRecord) -> (MutantId, (SourcePath, MutantRecord)) -> Either CampaignFailure (Map MutantId (SourcePath, MutantRecord))
    withRecord byId (mutant, entry) = case Map.lookup mutant byId of
        Nothing -> Right (Map.insert mutant entry byId)
        Just existing
            | existing == entry -> Right byId
            | otherwise -> Left (ConflictingMutantId mutant)

-- | A finished baseline run of a suite, as the adapter observed it.
type BaselineRun :: Type
data BaselineRun = BaselineRun
    { baselineEnding :: ProcessEnding
    , baselineTracedNames :: [FilePath]
    -- ^ The names in the run's trace directory, in any order.
    , baselineOutput :: BaselineOutputPaths
    -- ^ The files that hold the run's standard output and standard error.
    }
    deriving stock (Eq, Show)

{- | The suites that reached each mutant in the baseline, given the campaign's mutant ids and each suite's baseline run by the suite's id.
Each baseline comes beside a value of the caller's.
A baseline that didn't exit with status 0 fails with @BaselineFailedIn@, the suite, its ending, and the files of its output, so a reader finds what the suite printed.
A traced name that isn't the id of a mutant of the campaign, in 16 lowercase hexadecimal digits, fails with @UnknownTracedMutant@.
Every suite's ending counts before any traced name, so a failed baseline wins over an unknown name in another suite.
A suite's names count in ascending order, so the order of a directory's listing never decides the failure.
The result maps every mutant id to the suites that reached it, each with the value that the caller gave beside its baseline.
A mutant without a reaching suite maps to the empty map.
The caller thus never looks a reaching suite up again.
-}
baselineReach :: forall suite. Set MutantId -> Map Text (BaselineRun, suite) -> Either CampaignFailure (Map MutantId (Map Text suite))
baselineReach mutants runsWithValues = do
    case [(suite, run) | (suite, run) <- Map.toAscList runs, baselineEnding run /= ExitedWith 0] of
        (suite, run) : _ -> Left (BaselineFailedIn suite (baselineEnding run) (baselineOutputStandardOutput (baselineOutput run)) (baselineOutputStandardError (baselineOutput run)))
        [] -> Right ()
    traced <- Map.traverseWithKey (\suite run -> Set.fromList <$> traverse (tracedMutant suite) (sort (baselineTracedNames run))) runs
    Right (Map.fromSet (\mutant -> Map.map snd (Map.restrictKeys runsWithValues (Map.keysSet (Map.filter (Set.member mutant) traced)))) mutants)
  where
    runs :: Map Text BaselineRun
    runs = Map.map fst runsWithValues

    tracedMutant :: Text -> FilePath -> Either CampaignFailure MutantId
    tracedMutant suite name = case parseMutantId (Text.pack name) of
        Right mutant | mutant `Set.member` mutants -> Right mutant
        _ -> Left (UnknownTracedMutant suite name)

{- | The native report of a campaign, given each suite's setup by its id and each mutable file's mutants with their statuses.
A suite's record takes its executable, its working directory, and its changes, and never its resolved environment.
Every file stays in the report, a file without mutants included.
-}
campaignReport :: Map Text SuiteSetup -> Map SourcePath [(MutantRecord, MutantStatus)] -> Report
campaignReport setups files = Report (record <$> setups) (map (uncurry ReportedMutant) <$> files)
  where
    record :: SuiteSetup -> SuiteRecord
    record setup = SuiteRecord (setupExecutable setup) (setupWorkingDirectory setup) (setupChanges setup)
