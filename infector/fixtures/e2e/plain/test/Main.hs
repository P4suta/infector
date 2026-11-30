module Main (main) where

import Layout (paddedWidth, rowWidth)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  expect "rowWidth adds both widths" (rowWidth 3 4 == 7)
  expect "paddedWidth without padding keeps the content width" (paddedWidth 5 0 == 5)

expect :: String -> Bool -> IO ()
expect description holds
  | holds = pure ()
  | otherwise = hPutStrLn stderr ("failed: " ++ description) >> exitFailure
