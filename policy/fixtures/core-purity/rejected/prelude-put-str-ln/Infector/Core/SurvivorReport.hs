module Infector.Core.SurvivorReport (reportSurvivors) where

reportSurvivors :: Int -> IO ()
reportSurvivors survivors = putStrLn (show survivors <> " mutants survived")
