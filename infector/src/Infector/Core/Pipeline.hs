{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The decisions that the adapter of @infector run@ would otherwise make on its own, each a pure function.
The adapter only reads, writes, and starts processes, and these functions decide what it reads and writes.
-}
module Infector.Core.Pipeline (
    CaptureEntries (..),
    captureEntries,
    cabalRequest,
    currentHashes,
    reportedFiles,
    RunOutcome (..),
    outcomeExit,
    markerLine,
    protocolPath,
    saltOfAnswer,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (isRight)
import Data.Kind (Type)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Infector.Core.CabalInvocation (
    CabalTestRequest (
        CabalTestRequest,
        requestBuildDirectory,
        requestExtraArguments,
        requestPluginPackageDb,
        requestPluginUnitId,
        requestSessionFile,
        requestTestWrapper
    ),
 )
import Infector.Core.CampaignFailure (
    CampaignFailure (MutantWithoutStatus, PathNotAbsolute, PathNotUnicode, UnexpectedCaptureEntry, UnusableRandomBytes),
    campaignExitStatus,
    renderCampaignFailure,
 )
import Infector.Core.CaptureProtocol (Salt, saltFromBytes)
import Infector.Core.CaptureWrapper (unnamedFailureMarker)
import Infector.Core.CommandLine (RunOptions (optionPluginPackageDb, optionPluginUnitId), UsageError, renderUsageError, usageText)
import Infector.Core.EnvironmentChange (unicodeText)
import Infector.Core.ExitStatus (ExitStatus (UsageError), completedExitStatus)
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds), inertText)
import Infector.Core.Result (MutantStatus, Summary)
import Infector.Core.Workspace (buildDirectory, sessionFilePath)
import Infector.Protocol.Digest (Digest, parseDigest)
import Infector.Protocol.Manifest (MutantRecord)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath)
import Infector.Protocol.Path (AbsolutePath, parseAbsolutePath)
import Infector.Protocol.Session (Session, SessionDigest, mutableSourcePath)

-- | The entries of a run's capture directory, each kind in ascending order of the names.
type CaptureEntries :: Type
data CaptureEntries = CaptureEntries
    { captureFileNames :: [FilePath]
    -- ^ The capture files, each named by 16 lowercase hexadecimal digits and @.json@.
    , failureMarkerNames :: [FilePath]
    -- ^ The failure markers, each named by 16 lowercase hexadecimal digits and @.failure@ or by the fixed name of a marker without an executable.
    }
    deriving stock (Eq, Show)

{- | The capture files and the failure markers among the names in a run's capture directory.
The directory is fresh and only wrappers write there, so every other name fails with @UnexpectedCaptureEntry@.
That covers a wrapper's leftover temporary file and a name in uppercase digits, and the failure names the first such name in ascending order.
-}
captureEntries :: [FilePath] -> Either CampaignFailure CaptureEntries
captureEntries names = case sort [name | name <- names, not (isCapture name || isMarker name)] of
    stray : _ -> Left (UnexpectedCaptureEntry stray)
    [] -> Right (CaptureEntries (sort (filter isCapture names)) (sort (filter isMarker names)))
  where
    isCapture :: FilePath -> Bool
    isCapture = digitsBefore ".json"

    isMarker :: FilePath -> Bool
    isMarker name = name == unnamedFailureMarker || digitsBefore ".failure" name

    -- Whether a name is 16 lowercase hexadecimal digits followed by this suffix.
    digitsBefore :: Text -> FilePath -> Bool
    digitsBefore suffix name = maybe False (isRight . parseDigest) (Text.stripSuffix suffix (Text.pack name))

{- | The one invocation of cabal, given the run options, the project root, the session digest, and the path of the infector executable.
The build directory and the session file come from the workspace, the plugin comes from the options, and the executable is the test wrapper.
The request passes no extra argument.
-}
cabalRequest :: RunOptions -> FilePath -> SessionDigest -> FilePath -> CabalTestRequest
cabalRequest options root digest executable =
    CabalTestRequest
        { requestBuildDirectory = buildDirectory root
        , requestPluginPackageDb = optionPluginPackageDb options
        , requestPluginUnitId = optionPluginUnitId options
        , requestSessionFile = sessionFilePath root digest
        , requestTestWrapper = executable
        , requestExtraArguments = []
        }

{- | The current hash of each mutable file by its source path, which @campaignMutants@ takes.
It takes the session and the digest of each file's bytes by the file's absolute path.
A mutable file without a digest has no entry, and a digest of a path that isn't mutable stays out.
-}
currentHashes :: Session -> Map AbsolutePath Digest -> Map SourcePath Digest
currentHashes campaignSession digests = Map.fromList [(source, digest) | (path, digest) <- Map.toList digests, Just source <- [mutableSourcePath campaignSession path]]

{- | Each mutable file's mutants with their statuses, the input of the report, given the campaign's mutants and the mutant phase's statuses.
Every file stays, a file without mutants included, and each file's mutants follow the ascending order of their ids.
A mutant without a status fails with @MutantWithoutStatus@, which names the first such mutant in ascending order of the ids.
A status of an id that isn't a mutant of the campaign stays out.
-}
reportedFiles :: Map SourcePath (Map MutantId MutantRecord) -> Map MutantId MutantStatus -> Either CampaignFailure (Map SourcePath [(MutantRecord, MutantStatus)])
reportedFiles mutants statuses = case Set.lookupMin (Set.unions (map Map.keysSet (Map.elems mutants)) `Set.difference` Map.keysSet statuses) of
    Just mutant -> Left (MutantWithoutStatus mutant)
    Nothing -> Right (Map.map withStatuses mutants)
  where
    withStatuses :: Map MutantId MutantRecord -> [(MutantRecord, MutantStatus)]
    withStatuses file = Map.elems (Map.intersectionWith (,) file statuses)

-- | How a run of @infector@ ended.
type RunOutcome :: Type
data RunOutcome
    = -- | The command line was wrong.
      UsageFailed UsageError
    | -- | The campaign stopped with this failure before it had results.
      CampaignStopped CampaignFailure
    | -- | The campaign completed with these counts of its results.
      CampaignCompleted Summary
    deriving stock (Eq, Show)

{- | The lines that @infector@ writes to its standard error, each without its line feed, and the status that it exits with.
A usage error gives its line, then the lines of the usage text, and @UsageError@.
A campaign failure gives the lines of its rendering and its own exit status.
A completed campaign gives no line and the status of its counts.
-}
outcomeExit :: RunOutcome -> ([Text], ExitStatus)
outcomeExit outcome = case outcome of
    UsageFailed failure -> (renderUsageError failure : Text.lines usageText, UsageError)
    CampaignStopped failure -> (Text.lines (renderCampaignFailure failure), campaignExitStatus failure)
    CampaignCompleted summary -> ([], completedExitStatus summary)

{- | The line of a failure marker from the marker's bytes, as a campaign failure holds it.
The bytes decode as UTF-8, and each byte that isn't UTF-8 becomes the replacement character.
Only the text before the first line feed counts, and it then goes through @inertText@, so a corrupt marker can't steer a terminal.
-}
markerLine :: ByteString -> Text
markerLine bytes = inertText EscapeLineFeeds (Text.unpack (Text.takeWhile (/= '\n') (decodeUtf8Lenient bytes)))

{- | A path from an answer as the protocol takes it, the one place where the program turns such a path into text.
A path with a character that's no Unicode scalar value fails with @PathNotUnicode@, before any other rule, so nothing converts it lossily.
That character is a lone surrogate, which the file-system encoding gives for each byte that isn't UTF-8.
Otherwise a path that doesn't start with @/@ fails with @PathNotAbsolute@.
-}
protocolPath :: FilePath -> Either CampaignFailure AbsolutePath
protocolPath path = case unicodeText path of
    Nothing -> Left (PathNotUnicode path)
    Just text -> maybe (Left (PathNotAbsolute path)) Right (parseAbsolutePath text)

{- | The salt of the bytes that the request for 16 random bytes answered.
Another count than 16 fails with @UnusableRandomBytes@ and the count, so the program never improvises a salt.
-}
saltOfAnswer :: ByteString -> Either CampaignFailure Salt
saltOfAnswer bytes = maybe (Left (UnusableRandomBytes (ByteString.length bytes))) Right (saltFromBytes bytes)
