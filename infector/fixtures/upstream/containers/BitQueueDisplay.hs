module Main (main) where

import Control.Monad (unless)
import Data.Bits (finiteBitSize)
import Data.List (elemIndices, stripPrefix)
import System.Exit (die, exitFailure)
import Text.Read (readMaybe)
import Utils.Containers.Internal.BitQueue (emptyQB)

main :: IO ()
main = do
    bits <- maybe (die "invalid bit queue display") pure (stripPrefix "BQ" (show emptyQB) >>= readMaybe)
    let shape = (length bits `quotRem` finiteBitSize (0 :: Word), elemIndices True bits)
    putStrLn ("bit queue display: " ++ show shape)
    unless (shape == ((2, 0), [0])) exitFailure
