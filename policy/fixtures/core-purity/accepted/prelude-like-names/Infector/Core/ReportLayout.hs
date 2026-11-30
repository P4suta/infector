module Infector.Core.ReportLayout (Layout (..), readFile', layoutWidth) where

data Layout = Layout
    { printWidth :: Int
    , printed :: Bool
    }

readFile' :: String -> [String]
readFile' = lines

layoutWidth :: Layout -> Int
layoutWidth layout = if printed layout then printWidth layout else 0
