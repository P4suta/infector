{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The paths of a campaign's workspace below the project root, each a pure function of the root, the session digest, and the run id.
The module also gives the path of a name in a directory and the file of a report target, so the campaign program joins no path itself.
The paths join their parts with @/@, since this module imports nothing below @System@.
-}
module Infector.Core.Workspace (
    buildDirectory,
    gitignorePath,
    gitignoreContent,
    planPath,
    manifestDirectory,
    isManifestFile,
    pathIn,
    projectPath,
    reportPath,
    sessionFilePath,
    sessionsDirectory,
    runsDirectory,
    runDirectory,
    earlierRuns,
    captureDirectory,
    numberedSuites,
    baselineTraceDirectory,
    suiteTemporaryDirectory,
    suiteCoverageFile,
    BaselineOutputPaths (..),
    baselineOutputPaths,
    MutantRunPaths (..),
    mutantRunPaths,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Protocol.Digest (parseDigest, renderDigest)
import Infector.Protocol.MutantIdentity (MutantId, renderMutantId)
import Infector.Protocol.Session (SessionDigest, sessionFileName)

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

-- | The path of an entry's name, or of a path relative to this directory, in this directory.
pathIn :: FilePath -> FilePath -> FilePath
pathIn = (</>)

-- | Resolve a command-line path from the directory where the campaign started.
projectPath :: FilePath -> FilePath -> FilePath
projectPath root target
    | "/" `isPrefixOf` target = target
    | otherwise = root </> target

-- | The report destination in the project.
reportPath :: FilePath -> FilePath -> FilePath
reportPath = projectPath

-- | Whether a file below the manifest directory is a manifest: its name ends in @.infector.json@.
isManifestFile :: FilePath -> Bool
isManifestFile = isSuffixOf ".infector.json"

-- | The session file in the sessions directory, with the name that @sessionFileName@ gives.
sessionFilePath :: FilePath -> SessionDigest -> FilePath
sessionFilePath root digest = sessionsDirectory root </> sessionFileName digest

-- | The directory @dist-infector/infector/sessions@, which holds the session files.
sessionsDirectory :: FilePath -> FilePath
sessionsDirectory root = infectorDirectory root </> "sessions"

-- | The directory @dist-infector/infector@, which holds infector's own files.
infectorDirectory :: FilePath -> FilePath
infectorDirectory root = buildDirectory root </> "infector"

-- | The directory @dist-infector/infector/runs@, which holds one directory for each run.
runsDirectory :: FilePath -> FilePath
runsDirectory root = infectorDirectory root </> "runs"

-- | The directory of the run with this id below the runs directory, named by the run id's 16 lowercase hexadecimal digits.
runDirectory :: FilePath -> RunId -> FilePath
runDirectory root (RunId run) = runsDirectory root </> Text.unpack (renderDigest run)

{- | The earlier runs among the entries of the runs directory, given the current run's id and the entries' names, in ascending order without repeats.
An entry belongs to an earlier run when its name is 16 lowercase hexadecimal digits other than the current run id's.
The program removes them when a run starts, so the current run never belongs to them, and neither does an entry with another name.
The result holds run ids, so the program parses no name and can't name a path of its own choosing for a removal.
-}
earlierRuns :: RunId -> [FilePath] -> [RunId]
earlierRuns current entries = Set.toAscList (Set.fromList [run | entry <- entries, Right digest <- [parseDigest (Text.pack entry)], let run = RunId digest, run /= current])

-- | The capture directory @captures@ in a run's directory.
captureDirectory :: FilePath -> FilePath
captureDirectory run = run </> "captures"

-- | Each suite's value with the suite's number, its position in the ascending order of the suites' ids counted from 1, so no suite lacks a number.
numberedSuites :: Map Text a -> Map Text (Int, a)
numberedSuites suites = snd (Map.mapAccum (\number value -> (number + 1, (number, value))) 1 suites)

-- | The trace directory of the baseline of the suite with this number, @baseline/\<number\>@ in a run's directory.
baselineTraceDirectory :: FilePath -> Int -> FilePath
baselineTraceDirectory run number = run </> "baseline" </> show number

-- | Keep temporary files outside the directory that holds activation witnesses.
suiteTemporaryDirectory :: FilePath -> FilePath
suiteTemporaryDirectory trace = trace <> ".tmp"

-- | Each invocation of a coverage-enabled executable writes its own counters.
suiteCoverageFile :: FilePath -> FilePath
suiteCoverageFile trace = trace <> ".tix"

-- | The files that hold a baseline's standard output and standard error.
type BaselineOutputPaths :: Type
data BaselineOutputPaths = BaselineOutputPaths
    { baselineOutputStandardOutput :: FilePath
    , baselineOutputStandardError :: FilePath
    }
    deriving stock (Eq, Show)

{- | The output files of the baseline of the suite with this number, @baseline/\<number\>.stdout@ and @baseline/\<number\>.stderr@ in a run's directory.
They sit beside the trace directory and never inside it, since every name in a trace directory counts as a traced mutant.
-}
baselineOutputPaths :: FilePath -> Int -> BaselineOutputPaths
baselineOutputPaths run number = BaselineOutputPaths (baselineTraceDirectory run number <> ".stdout") (baselineTraceDirectory run number <> ".stderr")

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
mutantRunPaths run mutant number =
    MutantRunPaths
        { mutantRunTrace = directory </> "trace"
        , mutantRunStandardOutput = directory </> "stdout"
        , mutantRunStandardError = directory </> "stderr"
        }
  where
    directory :: FilePath
    directory = run </> "mutants" </> Text.unpack (renderMutantId mutant) </> show number
