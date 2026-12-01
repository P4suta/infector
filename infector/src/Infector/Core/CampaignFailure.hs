{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Every way a campaign can fail before it has results, as one closed type.
Each failure has an exit status and a rendering.
No constructor holds a value of the environment.
Constructors hold paths, suite ids, mutant ids, source paths, statuses, and the failures of other modules.
Four of them hold text read from a file, which never comes from the environment.
'CaptureFailed' holds the lines of the wrapper's failure markers, which hold a code and at most a variable's name.
'UnreadablePackage' holds the messages of Cabal-syntax about the package description.
'ModuleInternalError' holds the plugin's detail from a manifest, and 'UnknownTracedMutant' holds the name of a file in a trace directory.
-}
module Infector.Core.CampaignFailure (
    CampaignFailure (..),
    campaignExitStatus,
    renderCampaignFailure,
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Infector.Core.CaptureFile (CaptureFileFailure)
import Infector.Core.EnvironmentChange (ResolutionFailure)
import Infector.Core.ExitStatus (ExitStatus (BaselineFailed, BuildFailed, InfrastructureError))
import Infector.Core.MutableSources (PackageDescriptionFailure)
import Infector.Core.SuiteRun (ProcessEnding)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath)

-- | Why a campaign stopped before it had results.
type CampaignFailure :: Type
data CampaignFailure
    = -- | The project root holds no regular file whose name ends in @.cabal@.
      MissingPackageDescription
    | -- | The project root holds more than one such file, with their names in ascending order.
      AmbiguousPackageDescriptions [FilePath]
    | -- | Cabal-syntax can't read the package description at this path.
      UnreadablePackage FilePath PackageDescriptionFailure
    | -- | The package description at this path declares no test suite.
      PackageWithoutTestSuite FilePath
    | -- | At least one wrapper wrote a failure marker, with the markers' lines in ascending order.
      CaptureFailed [Text]
    | -- | The process of cabal didn't start.
      CabalDidNotStart
    | -- | Cabal exited with this status other than 0.
      BuildFailedWithStatus Int
    | -- | The capture file at this path doesn't decode.
      UndecodableCapture FilePath CaptureFileFailure
    | -- | The capture file at this path doesn't resolve with the campaign's salt and snapshot.
      UnresolvableCapture FilePath ResolutionFailure
    | -- | The build plan gives the local test suite with this id no @bin-file@.
      SuiteWithoutExecutable Text
    | -- | No capture names the executable of the local test suite with this id.
      SuiteWithoutCapture Text
    | -- | The capture file at this path names an executable that no local test suite has.
      CaptureWithoutSuite FilePath
    | -- | More than one capture file names this executable, with their paths in ascending order.
      DuplicateCaptures FilePath [FilePath]
    | {- | Some mutable files have no current manifest.
      Each such file comes with the manifests that were stale for it, and the manifests that didn't decode come once, all in ascending order.
      -}
      MissingManifests (NonEmpty (SourcePath, [FilePath])) [FilePath]
    | -- | The plugin failed on the mutable file with this source path, with the module's detail.
      ModuleInternalError SourcePath Text
    | -- | The current manifests come from different builds of the plugin, with their paths in ascending order.
      MixedPluginBuilds [FilePath]
    | -- | The current manifests of the mutable file with this source path disagree on their outcome, with their paths in ascending order.
      DisagreeingManifests SourcePath [FilePath]
    | -- | Two different mutant records have this id.
      ConflictingMutantId MutantId
    | -- | The baseline of the suite with this id ended this way, which isn't the status 0.
      BaselineFailedIn Text ProcessEnding
    | -- | The baseline of the suite with this id traced this name, which isn't the id of a mutant of the campaign.
      UnknownTracedMutant Text FilePath
    deriving stock (Eq, Show)

{- | The exit status of a failed campaign.
A failed build gives @BuildFailed@, a failed baseline gives @BaselineFailed@, and every other failure gives @InfrastructureError@.
-}
campaignExitStatus :: CampaignFailure -> ExitStatus
campaignExitStatus failure = case failure of
    BuildFailedWithStatus _ -> BuildFailed
    BaselineFailedIn _ _ -> BaselineFailed
    MissingPackageDescription -> InfrastructureError
    AmbiguousPackageDescriptions _ -> InfrastructureError
    UnreadablePackage _ _ -> InfrastructureError
    PackageWithoutTestSuite _ -> InfrastructureError
    CaptureFailed _ -> InfrastructureError
    CabalDidNotStart -> InfrastructureError
    UndecodableCapture _ _ -> InfrastructureError
    UnresolvableCapture _ _ -> InfrastructureError
    SuiteWithoutExecutable _ -> InfrastructureError
    SuiteWithoutCapture _ -> InfrastructureError
    CaptureWithoutSuite _ -> InfrastructureError
    DuplicateCaptures _ _ -> InfrastructureError
    MissingManifests _ _ -> InfrastructureError
    ModuleInternalError _ _ -> InfrastructureError
    MixedPluginBuilds _ -> InfrastructureError
    DisagreeingManifests _ _ -> InfrastructureError
    ConflictingMutantId _ -> InfrastructureError
    UnknownTracedMutant _ _ -> InfrastructureError

{- | The failure as text that starts with @infector: @ and names what failed and which file, suite, or mutant it concerns.
Missing manifests give one line for the files and then one line for each stale or undecodable manifest, and every other failure gives one line.
A detail of the plugin may hold line feeds of its own.
-}
renderCampaignFailure :: CampaignFailure -> Text
renderCampaignFailure _ = "stub"
