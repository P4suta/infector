module Main (main) where

import Control.Monad (unless)
import Data.Graph (graphFromEdges)
import Debug.Trace (trace)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode (ExitSuccess), die, exitFailure)
import System.Process (readProcessWithExitCode)

data Key = Stored Int | Query Int

value :: Key -> Int
value (Stored n) = n
value (Query n) = n

marker :: String
marker = "compared query key"

instance Eq Key where
    a == b = compare a b == EQ

instance Ord Key where
    compare (Stored a) (Stored b) = compare a b
    compare a b = trace marker (compare (value a) (value b))

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["lookup"] -> do
            let (_, _, vertexFromKey) = graphFromEdges [((), Stored n, []) | n <- [0 .. 1022]]
            print (vertexFromKey (Query 1022))
        [] -> do
            executable <- getExecutablePath
            (code, output, diagnostics) <- readProcessWithExitCode executable ["lookup"] ""
            unless (code == ExitSuccess) (die diagnostics)
            putStr output
            let comparisons = length (filter (== marker) (lines diagnostics))
            putStrLn ("key comparisons: " <> show comparisons)
            -- A balanced search over 1,023 keys has ten levels, each with room for two comparisons.
            unless (lines output == ["Just 1022"] && comparisons > 0 && comparisons <= 20) exitFailure
        _ -> die "unexpected lookup arguments"
