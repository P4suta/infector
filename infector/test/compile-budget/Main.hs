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
import System.Process (callProcess)
import Text.Printf (printf)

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
  where
    declaration :: Int -> [String]
    declaration index =
        let name = "f" <> show index
         in [name <> " :: Int -> Int", name <> " x = x + " <> show index]

    absolute :: FilePath -> IO AbsolutePath
    absolute path = maybe (fail ("expected an absolute path for " <> path)) pure (parseAbsolutePath (Text.pack path))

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
