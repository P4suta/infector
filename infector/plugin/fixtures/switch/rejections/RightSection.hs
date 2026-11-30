module RightSection (rightSection, leftSection) where

rightSection :: [Int] -> [Int]
rightSection = map (+ 1)

leftSection :: [Int] -> [Int]
leftSection = map (10 +)
