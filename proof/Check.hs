-- | Recheck the theorems and reproduce the Haskell included by both packages.
module Main (main) where

import Control.Monad (unless)
import Data.Char (isAlphaNum)
import Data.List (dropWhileEnd, isPrefixOf)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import System.Process (readProcess)

main :: IO ()
main = do
    arguments <- getArgs
    root <- getCurrentDirectory
    let sources = ["BooleanEquivalence.v", "Examples.v", "Extract.v"]
        productFile = "infector/plugin/protocol/Infector/Protocol/BooleanKernel.inc"
        proofImage = "rocq/rocq-prover:9.1.1@sha256:9a1e969649a3cc3c6f310d5be5a842e2187384560337c6c0807aba9f8565efba"
    mapM_ (checkSource . (root </>) . ("proof" </>)) sources
    output <-
        readProcess
            "docker"
            [ "run"
            , "--rm"
            , "--platform"
            , "linux/amd64"
            , "--network"
            , "none"
            , "--cpus"
            , "2"
            , "--memory"
            , "2g"
            , "--volume"
            , (root </> "proof") <> ":/sources:ro"
            , "--workdir"
            , "/tmp"
            , proofImage
            , "sh"
            , "-ec"
            , unlines
                [ "cp /sources/*.v ."
                , "rocq compile BooleanEquivalence.v"
                , "rocq compile Examples.v"
                , "rocq compile Extract.v"
                , "rocq check -silent -o BooleanEquivalence Examples Extract 2>&1"
                , "cat BooleanKernel.hs"
                ]
            ]
            ""
    let (audit, generated) = break ("module BooleanKernel where" `isPrefixOf`) (lines output)
        (theorems, context) = span (== "Closed under the global context") audit
    unless (length theorems == 4 && "* Axioms: <none>" `elem` context) (die ("Unexpected proof assumptions: " <> unlines audit))
    body <- case generated of
        _ : rest -> pure (unlines (dropWhileEnd null rest))
        [] -> die "Rocq did not produce the Haskell module."
    case arguments of
        ["--write"] -> writeFile productFile body
        [] -> do
            shipped <- readFile productFile
            unless (shipped == body) (die "The shipped Boolean checker differs from Rocq extraction.")
        _ -> die "Usage: mise run proof [--write]"

checkSource :: FilePath -> IO ()
checkSource path = do
    source <- readFile path
    let tokens = words [if isAlphaNum c || c == '_' then c else ' ' | c <- source]
        forbidden = ["Admitted", "admit", "Abort", "Axiom", "Axioms", "Conjecture", "Parameter", "Parameters", "bypass_check"]
    unless (null (filter (`elem` forbidden) tokens)) (die ("Unfinished proof or unchecked assumption in " <> path))
