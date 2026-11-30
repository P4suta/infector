-- | The command-line interface, which accepts no command yet.
module Main (main) where

import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
    hPutStrLn stderr "infector: no command exists yet"
    exitWith (ExitFailure 64)
