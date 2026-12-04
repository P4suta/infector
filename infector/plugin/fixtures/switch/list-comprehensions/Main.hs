module Main (main) where

splitModel :: Int -> [(Int, Int)] -> ([(Int, Int)], [(Int, Int)])
splitModel n xs =
    ( [(k, v) | (k, v) <- xs, k < n]
    , [(k, v) | (k, v) <- xs, k > n]
    )

gather :: Int -> [Int]
gather n = [y + 1 | x <- [j - 1 | j <- [3, n]], let y = x + 2, y > n]

main :: IO ()
main = do
    print (splitModel 2 [(1, 10), (2, 20), (3, 30)])
    print (gather 4)
