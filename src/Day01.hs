module Day01 (part1, part2) where

import Data.List (group, sort, sortOn)

-- | Multiply the three most frequent numbers in the input.
part1 :: String -> Int
part1 = product . map head . take 3 . largestGroups . parseNumbers

part2 :: String -> Int
part2 _ = 0

-- | One number per line.
parseNumbers :: String -> [Int]
parseNumbers = map read . lines

-- | Groups of equal numbers, largest group first.
largestGroups :: [Int] -> [[Int]]
largestGroups = reverse . sortOn length . group . sort
