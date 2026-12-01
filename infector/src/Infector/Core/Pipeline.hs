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
) where

import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CabalInvocation (CabalTestRequest (CabalTestRequest))
import Infector.Core.CampaignFailure (CampaignFailure (CabalDidNotStart))
import Infector.Core.CommandLine (RunOptions)
import Infector.Protocol.Digest (Digest, digestOf)
import Infector.Protocol.MutantIdentity (SourcePath, parseSourcePath)
import Infector.Protocol.Path (AbsolutePath)
import Infector.Protocol.Session (Session, SessionDigest)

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
captureEntries _ = Left CabalDidNotStart

{- | The one invocation of cabal, given the run options, the project root, the session digest, and the path of the infector executable.
The build directory and the session file come from the workspace, the plugin comes from the options, and the executable is the test wrapper.
The request passes no extra argument.
-}
cabalRequest :: RunOptions -> FilePath -> SessionDigest -> FilePath -> CabalTestRequest
cabalRequest _ _ _ _ = CabalTestRequest "stub" "stub" (UnitId "stub") "stub" "stub" ["stub"]

{- | The current hash of each mutable file by its source path, which @campaignMutants@ takes.
It takes the session and the digest of each file's bytes by the file's absolute path.
A mutable file without a digest has no entry, and a digest of a path that isn't mutable stays out.
-}
currentHashes :: Session -> Map AbsolutePath Digest -> Map SourcePath Digest
currentHashes _ _ = either (const Map.empty) (\path -> Map.singleton path (digestOf "stub")) (parseSourcePath "stub")
