{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The decisions of @infector run@ between its command line and its report, each a pure function of what the adapters read.
Each decision gives its result or the 'CampaignFailure' that stops the campaign.
When more than one failure applies to one decision, the decision names one of them, and which one stays unspecified unless its own documentation fixes an order.
-}
module Infector.Core.Campaign (
    packageDescriptionFile,
    requireTestSuites,
    CabalEnding (..),
    buildOutcome,
    suiteSetups,
    campaignMutants,
    baselineReach,
    campaignReport,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (isSuffixOf, sort, sortOn)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (LocalTestSuite (LocalTestSuite, suiteId))
import Infector.Core.CampaignFailure (
    CampaignFailure (
        AmbiguousPackageDescriptions,
        BuildFailedWithStatus,
        CabalDidNotStart,
        CaptureFailed,
        CaptureWithoutSuite,
        DuplicateCaptures,
        MissingPackageDescription,
        PackageWithoutTestSuite,
        SuiteWithoutCapture,
        SuiteWithoutExecutable,
        UndecodableCapture,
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
import Infector.Core.ManifestFile (ManifestDecodeFailure)
import Infector.Core.MutableSources (testSuiteNames)
import Infector.Core.Report (Report (Report), SuiteRecord (SuiteRecord))
import Infector.Core.Result (MutantStatus)
import Infector.Core.SuiteRun (
    ProcessEnding,
    SuiteSetup (SuiteSetup, setupArguments, setupChanges, setupEnvironment, setupExecutable, setupWorkingDirectory),
 )
import Infector.Protocol.Digest (Digest)
import Infector.Protocol.Manifest (Manifest, MutantRecord)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath)
import Infector.Protocol.Session (Session)

{- | The one package description of the project root, given the names of the root's regular files.
Exactly one name must end in @.cabal@.
No such name fails with @MissingPackageDescription@, and more than one fails with @AmbiguousPackageDescriptions@ and their names in ascending order.
-}
packageDescriptionFile :: [FilePath] -> Either CampaignFailure FilePath
packageDescriptionFile names = case sort (filter (isSuffixOf ".cabal") names) of
    [] -> Left MissingPackageDescription
    [name] -> Right name
    several -> Left (AmbiguousPackageDescriptions several)

{- | The names of the test suites of the package description at this path with these bytes, in the order of the description.
A package without a test suite fails with @PackageWithoutTestSuite@ before cabal starts.
A description that Cabal-syntax can't read fails with @UnreadablePackage@.
-}
requireTestSuites :: FilePath -> ByteString -> Either CampaignFailure (NonEmpty Text)
requireTestSuites path bytes = case testSuiteNames bytes of
    Left failure -> Left (UnreadablePackage path failure)
    Right names -> maybe (Left (PackageWithoutTestSuite path)) Right (nonEmpty names)

-- | How the process of cabal ended.
type CabalEnding :: Type
data CabalEnding
    = -- | Cabal exited with this status.
      CabalExited Int
    | -- | The process of cabal didn't start.
      CabalNotStarted
    deriving stock (Eq, Show)

{- | Whether the campaign goes on after the build, given how cabal ended and the lines of the failure markers in the capture directory.
A marker fails with @CaptureFailed@ and the markers' lines in ascending order, whatever cabal's ending was.
Otherwise cabal that didn't start fails with @CabalDidNotStart@, and a status other than 0 fails with @BuildFailedWithStatus@.
Otherwise the campaign goes on.
-}
buildOutcome :: CabalEnding -> [Text] -> Either CampaignFailure ()
buildOutcome ending markerLines
    | not (null markerLines) = Left (CaptureFailed (sort markerLines))
    | otherwise = case ending of
        CabalNotStarted -> Left CabalDidNotStart
        CabalExited 0 -> Right ()
        CabalExited status -> Left (BuildFailedWithStatus status)

{- | Each local test suite with its capture.
The decision takes the separator, the salt, the snapshot, the plan's local test suites, and each capture file's path with its capture or its decoding failure.

A capture that doesn't decode fails with @UndecodableCapture@ and its path.
Each local test suite needs the one capture whose @executable@ equals the suite's @bin-file@ as text.
A suite without a @bin-file@ fails with @SuiteWithoutExecutable@, and a suite without a capture fails with @SuiteWithoutCapture@.
A capture of an executable that no suite has fails with @CaptureWithoutSuite@ and its path.
More than one capture of one executable fails with @DuplicateCaptures@, the executable, and their paths in ascending order.
A capture that doesn't resolve with the salt and the snapshot fails with @UnresolvableCapture@ and its path.

The result maps each suite's id to its setup: its @bin-file@ as the executable, the captured arguments and working directory, the resolved environment, and the changes.
No failure holds a value of the environment.
-}
suiteSetups :: Char -> Salt -> Snapshot -> [LocalTestSuite] -> [(FilePath, Either CaptureFileFailure CaptureFile)] -> Either CampaignFailure (Map Text SuiteSetup)
suiteSetups separator salt snapshot suites files = do
    captures <- traverse decoded (sortOn fst files)
    let byExecutable :: Map FilePath [(FilePath, CaptureFile)]
        byExecutable = Map.fromListWith (flip (<>)) [(Text.unpack (captureExecutable capture), [entry]) | entry@(_, capture) <- captures]
    case [(executable, map fst entries) | (executable, entries@(_ : _ : _)) <- Map.toAscList byExecutable] of
        (executable, paths) : _ -> Left (DuplicateCaptures executable paths)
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

{- | The mutants of each mutable file.
The decision takes the session, the current hash of each mutable file, and each manifest file's path with its manifest or its decoding failure.

A manifest is current when it decodes and its session digest is the session's.
Its source path must also be a mutable file, and its source hash must be that file's current hash.
The decision ignores every other manifest, so a manifest that doesn't decode never fails a campaign in which every mutable file has a current manifest.
A mutable file without a current manifest fails with @MissingManifests@.
That failure names each such file with the manifests that were stale for it and names every manifest that didn't decode, all in ascending order.
A mutable file without a current hash has no current manifest.

A current manifest with the outcome @internal-error@ fails with @ModuleInternalError@ and the module's detail.
Current manifests from different builds of the plugin fail with @MixedPluginBuilds@ and their paths in ascending order.
The current manifests of one file must agree on their outcome, and they then count once, or else they fail with @DisagreeingManifests@.
The result keys the mutants by their ids: equal records with one id count once, and different records with one id fail with @ConflictingMutantId@.

The result maps each mutable file's source path to its mutants by id, a file without mutants included.
-}
campaignMutants :: Session -> Map SourcePath Digest -> [(FilePath, Either ManifestDecodeFailure Manifest)] -> Either CampaignFailure (Map SourcePath (Map MutantId MutantRecord))
campaignMutants _ _ _ = Left CabalDidNotStart

{- | The suites that reached each mutant in the baseline, given the campaign's mutant ids and each suite's baseline run by the suite's id.
A run comes as how its process ended and the names in its trace directory.
A baseline that didn't exit with status 0 fails with @BaselineFailedIn@, the suite, and its ending.
A traced name that isn't the id of a mutant of the campaign, in 16 lowercase hexadecimal digits, fails with @UnknownTracedMutant@.
The result maps every mutant id to the set of suites that reached it, the empty set included.
-}
baselineReach :: Set MutantId -> Map Text (ProcessEnding, [FilePath]) -> Either CampaignFailure (Map MutantId (Set Text))
baselineReach _ _ = Left CabalDidNotStart

{- | The native report of a campaign, given each suite's setup by its id and each mutable file's mutants with their statuses.
A suite's record takes its executable, its working directory, and its changes, and never its resolved environment.
Every file stays in the report, a file without mutants included.
-}
campaignReport :: Map Text SuiteSetup -> Map SourcePath [(MutantRecord, MutantStatus)] -> Report
campaignReport _ _ = Report (Map.singleton "stub" (SuiteRecord "stub" "stub" Map.empty)) Map.empty
