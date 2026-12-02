module Main (main) where

import Fields (Ops (Ops))
import Mutual (first)
import Nested (nested, plusArgument)
import OwnField (Pair (Pair), fieldSum)
import Shadowing

main :: IO ()
main =
    mapM_
        putStrLn
        [ "untouched: " <> show (untouched 3 4)
        , "other operator: " <> show (otherOperator 3 4)
        , "argument: " <> show (argument max 3 4)
        , "lambda: " <> show (lambda max 3 4)
        , "alternative: " <> show (alternative (Just max) 3 4)
        , "let function: " <> show (letFunction 3 4)
        , "let pattern: " <> show (letPattern 3 4)
        , "where function: " <> show (whereFunction 3 4)
        , "where pattern: " <> show (wherePattern 3 4)
        , "pattern guard: " <> show (patternGuard 3 4)
        , "let guard: " <> show (letGuard 3 4)
        , "statement: " <> show (statement 3 4)
        , "generator: " <> show (generator 3 4)
        , "wildcard: " <> show (wildcard (Ops max) 3 4)
        , "pun: " <> show (pun (Ops max) 3 4)
        , "branch: " <> show (branch True 3 4)
        , "nested: " <> show (nested max 3 4)
        , "plus argument: " <> show (plusArgument max 3 4)
        , "own field: " <> show (fieldSum (Pair max) 3 4)
        , "mutual: " <> show (first (3 :: Int) True)
        ]
