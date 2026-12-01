{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The paths of a campaign's workspace below the project root, each a pure function of the root, the session digest, and the run id.
The paths join their parts with @/@, since this module imports nothing below @System@.
-}
module Infector.Core.Workspace (
    buildDirectory,
    gitignorePath,
    gitignoreContent,
    planPath,
    manifestDirectory,
    isManifestFile,
    sessionFilePath,
    runsDirectory,
    runDirectory,
    earlierRuns,
    captureDirectory,
    suiteNumbers,
    baselineTraceDirectory,
    MutantRunPaths (..),
    mutantRunPaths,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (isSuffixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Infector.Core.CaptureProtocol (RunId)
import Infector.Protocol.MutantIdentity (MutantId)
import Infector.Protocol.Session (SessionDigest)

-- | The build directory @dist-infector@ in the project root.
buildDirectory :: FilePath -> FilePath
buildDirectory root = root </> "dist-infector"

-- | The file @.gitignore@ in the build directory.
gitignorePath :: FilePath -> FilePath
gitignorePath root = buildDirectory root </> ".gitignore"

-- | The content of that file, @*@ and a line feed, which keeps the whole build directory out of git.
gitignoreContent :: ByteString
gitignoreContent = "*\n"

-- | The build plan that cabal writes, @cache/plan.json@ in the build directory.
planPath :: FilePath -> FilePath
planPath root = buildDirectory root </> "cache" </> "plan.json"

-- | The directory @build@ in the build directory, below which the plugin writes its manifests.
manifestDirectory :: FilePath -> FilePath
manifestDirectory root = buildDirectory root </> "build"

-- | Joins two parts of a path with @/@.
(</>) :: FilePath -> FilePath -> FilePath
parent </> child = parent <> "/" <> child

infixr 5 </>

-- | Whether a file below the manifest directory is a manifest: its name ends in @.infector.json@.
isManifestFile :: FilePath -> Bool
isManifestFile = isSuffixOf ".infector.json"

-- | The session file below @dist-infector/infector/sessions@, with the name that @sessionFileName@ gives.
sessionFilePath :: FilePath -> SessionDigest -> FilePath
sessionFilePath _ _ = "stub"

-- | The directory @dist-infector/infector/runs@, which holds one directory for each run.
runsDirectory :: FilePath -> FilePath
runsDirectory _ = "stub"

-- | The directory of the run with this id below the runs directory, named by the run id's 16 lowercase hexadecimal digits.
runDirectory :: FilePath -> RunId -> FilePath
runDirectory _ _ = "stub"

{- | The entries of the runs directory that belong to earlier runs, given the current run's id and the entries' names, in ascending order.
An entry belongs to an earlier run when its name is 16 lowercase hexadecimal digits other than the current run id's.
The adapter removes them when a run starts, so the current run never belongs to them, and neither does an entry with another name.
-}
earlierRuns :: RunId -> [FilePath] -> [FilePath]
earlierRuns _ _ = ["stub"]

-- | The capture directory @captures@ in a run's directory.
captureDirectory :: FilePath -> FilePath
captureDirectory _ = "stub"

-- | The number of each suite by its position in the ascending order of the suites' ids, counted from 1.
suiteNumbers :: Set Text -> Map Text Int
suiteNumbers _ = Map.singleton "stub" 0

-- | The trace directory of the baseline of the suite with this number, @baseline/\<number\>@ in a run's directory.
baselineTraceDirectory :: FilePath -> Int -> FilePath
baselineTraceDirectory _ _ = "stub"

-- | The paths of one run of a mutant in a suite.
type MutantRunPaths :: Type
data MutantRunPaths = MutantRunPaths
    { mutantRunTrace :: FilePath
    , mutantRunStandardOutput :: FilePath
    , mutantRunStandardError :: FilePath
    }
    deriving stock (Eq, Show)

{- | The paths of the run of this mutant in the suite with this number, in a run's directory.
They're @trace@, @stdout@, and @stderr@ in @mutants/\<mutant id\>/\<number\>@.
-}
mutantRunPaths :: FilePath -> MutantId -> Int -> MutantRunPaths
mutantRunPaths _ _ _ = MutantRunPaths "stub" "stub" "stub"
