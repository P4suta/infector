{-# LANGUAGE DisambiguateRecordFields, NamedFieldPuns, NoFieldSelectors #-}

module Main (main) where

data Reducer = Reducer {sum :: [Int] -> Int}

reduce :: Reducer -> Int
reduce (Reducer combine) = combine [2,3]

main :: IO ()
main = print (reduce (Reducer {sum}), reduce (start {sum}), reduce (start {sum = sum}))
  where
    start = Reducer (error "unused reducer")
