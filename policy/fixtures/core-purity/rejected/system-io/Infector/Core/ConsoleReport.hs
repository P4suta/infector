module Infector.Core.ConsoleReport (reportSurvivors) where

import System.IO (hPutStrLn, stderr)

reportSurvivors :: Int -> IO ()
reportSurvivors survivors = hPutStrLn stderr (show survivors <> " mutants survived")
