{- HLINT ignore "Avoid restricted module" -}
module Infector.Core.ConsoleReport (report) where

import System.IO (hPutStrLn, stderr)

report :: String -> IO ()
report = hPutStrLn stderr
