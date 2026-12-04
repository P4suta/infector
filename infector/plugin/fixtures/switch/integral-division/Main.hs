module Main (main) where

import Control.Exception (ArithException, evaluate, try)
import Prelude
import qualified Prelude as P

floored, modulo, truncated, remainderOf :: Integral a => a -> a -> a
floored x y = x `div` y
modulo = P.mod
truncated x y = (`quot` y) x
remainderOf x y = (x `P.rem`) y

shadowed, local :: (Int -> Int -> Int) -> Int -> Int -> Int
shadowed mod x y = mod (x `div` y) y
local div x y = x `div` y

overflow :: (Int -> Int -> Int) -> IO ()
overflow operation = do
    result <- try (evaluate (operation minBound (-1)))
    print (result :: Either ArithException Int)

main :: IO ()
main = do
    let pairs = [(-7, 3), (7, -3), (-7, -3), (7, 3)] :: [(Integer, Integer)]
    mapM_ (\operation -> print (map (uncurry operation) pairs)) [floored, modulo, truncated, remainderOf]
    mapM_ overflow [floored, modulo, truncated, remainderOf]
    print (shadowed const 7 3, local const 7 3)
