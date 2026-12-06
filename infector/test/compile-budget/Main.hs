{-# LANGUAGE OverloadedStrings #-}

-- | Compare elapsed compiler time for ordinary and instrumented builds of the same 5,000-site module.
module Main (main) where

import Control.Monad (unless, void)
import Data.ByteString qualified as Bytes
import Data.Kind (Type)
import Data.List (sort)
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTimeNSec)
import Infector.Core.ManifestFile (decodeManifest)
import Infector.Protocol.Manifest (Instrumentation (instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions), Manifest (manifestOutcome), ModuleOutcome (Instrumented, InternalError), MutantRecord (mutantOriginal, mutantReplacement, mutantSpan))
import Infector.Protocol.MutantIdentity (spanStartLine)
import Infector.Protocol.Session (AbsolutePath, encodeSession, parseAbsolutePath, session, sessionDigest, sessionFileName)
import System.Directory (canonicalizePath, createDirectory)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, readProcess)
import Text.Printf (printf)
import Text.Read (readMaybe)

siteCount :: Int
siteCount = 5000

type Build :: Type
data Build = Ordinary | WithPlugin

main :: IO ()
main = withSystemTempDirectory "infector-compile-budget" $ \temporary -> do
    hSetBuffering stdout LineBuffering
    root <- canonicalizePath temporary
    let source = root </> "Sites.hs"
    writeFile source (unlines ("module Sites where" : concatMap declaration [1 .. siteCount]))
    rootPath <- absolute root
    sourcePath <- absolute source
    configured <- either (fail . show) pure (session rootPath (Set.singleton sourcePath))
    let bytes = encodeSession configured
        option = root </> sessionFileName (sessionDigest bytes)
    Bytes.writeFile option bytes
    let pair = measurePair source option
    void (pair "warmup" WithPlugin)
    ratios <- sequence [pair "first" Ordinary, pair "second" WithPlugin, pair "third" Ordinary]
    unless (length (filter (<= 3) ratios) >= 2) (die "The median instrumented compile time ratio exceeds 3.")
    checkLoop root (root </> "third-instrumented")
  where
    declaration :: Int -> [String]
    declaration index =
        let name = "f" <> show index
         in [name <> " :: Int -> Int", name <> " x = x + " <> show index]

    absolute :: FilePath -> IO AbsolutePath
    absolute path = maybe (fail ("expected an absolute path for " <> path)) pure (parseAbsolutePath (Text.pack path))

-- | Measure client allocations using the interface from the timed build.
checkLoop :: FilePath -> FilePath -> IO ()
checkLoop root objects = do
    let source = root </> "Loop.hs"
        executable = root </> "loop"
    writeFile source $
        unlines
            [ "{-# LANGUAGE BangPatterns #-}"
            , "module Main (main) where"
            , "import Control.Exception (evaluate)"
            , "import GHC.Stats (RTSStats (allocated_bytes), getRTSStats)"
            , "import Sites (f101)"
            , "import System.Environment (getArgs, unsetEnv)"
            , "import System.Mem (performGC)"
            , "loop :: Int -> Int -> Int"
            , "loop 0 !total = total"
            , "loop n !total = loop (n - 1) (f101 total)"
            , "main :: IO ()"
            , "main = do"
            , "    [argument] <- getArgs"
            , "    n <- evaluate (read argument)"
            , "    mapM_ unsetEnv [\"INFECTOR_ACTIVE\", \"INFECTOR_TRACE\"]"
            , "    performGC"
            , "    before <- allocated_bytes <$> getRTSStats"
            , "    value <- evaluate (loop n 0)"
            , "    performGC"
            , "    after <- allocated_bytes <$> getRTSStats"
            , "    print (value, after - before)"
            ]
    callProcess "ghc" ["-v0", "-O1", "-c", "-i" <> objects, "-outputdir", objects, source]
    callProcess "ghc" ["-v0", "-O1", "-rtsopts", "-o", executable, objects </> "Main.o", objects </> "Sites.o"]
    let allocation :: Int -> IO Integer
        allocation n = do
            printed <- readProcess executable [show n, "+RTS", "-T", "-RTS"] ""
            case readMaybe printed of
                Just (value, bytes) | value == n * 101 -> pure bytes
                _ -> die ("Unexpected loop result: " <> printed)
    short <- allocation 10000
    long <- allocation 1000000
    printf "Loop allocation for 10,000 and 1,000,000 calls: %d and %d bytes\n" short long
    unless (long <= short + 65536) (die "The instrumented caller allocates in its arithmetic loop.")

measurePair :: FilePath -> FilePath -> String -> Build -> IO Double
measurePair source option label first = do
    let measure = compile source option label
    (ordinary, instrumented) <- case first of
        Ordinary -> (,) <$> measure Ordinary <*> measure WithPlugin
        WithPlugin -> flip (,) <$> measure WithPlugin <*> measure Ordinary
    let ratio = instrumented / ordinary
    printf "%s  ordinary %.3f s  instrumented %.3f s  ratio %.3fx\n" label ordinary instrumented ratio
    pure ratio

compile :: FilePath -> FilePath -> String -> Build -> IO Double
compile source option label build = do
    let suffix :: String
        flags :: [String]
        (suffix, flags) = case build of
            Ordinary -> ("ordinary", [])
            WithPlugin -> ("instrumented", ["-fplugin=Infector.Plugin", "-fplugin-opt=Infector.Plugin:" <> option, "-fplugin-trustworthy"])
        output = takeDirectory source </> (label <> "-" <> suffix)
    createDirectory output
    start <- getMonotonicTimeNSec
    callProcess "ghc" (["-v0", "-O1", "-c", "-fforce-recomp", "-outputdir", output] <> flags <> [source])
    end <- getMonotonicTimeNSec
    case build of
        Ordinary -> pure ()
        WithPlugin -> checkSites (output </> "Sites.hi.infector.json")
    pure (fromIntegral (end - start) / 1e9)

checkSites :: FilePath -> IO ()
checkSites path = do
    manifest <- either (fail . show) pure . decodeManifest =<< Bytes.readFile path
    case manifestOutcome manifest of
        InternalError reason -> fail (Text.unpack reason)
        Instrumented records -> do
            let mutants = instrumentationMutants records
                linesFound = sort (map (spanStartLine . mutantSpan) mutants)
                expectedLines = [2 * index + 1 | index <- [1 .. siteCount]]
                arithmetic mutant = mutantOriginal mutant == "+" && mutantReplacement mutant == "-"
            unless
                (linesFound == expectedLines && all arithmetic mutants && null (instrumentationRejected records) && null (instrumentationSkippedRegions records))
                (fail ("expected one accepted arithmetic mutation per function, found " <> show (length mutants) <> " mutants"))
