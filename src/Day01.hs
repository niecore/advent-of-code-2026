module Day01 (part1, part2) where

import Data.List (group, sort, sortOn)

-- | Multiply the three most frequent numbers in the input.
part1 :: String -> Int
part1 = product . map head . take 3 . largestGroups . parseNumbers

-- | Multiply the three least frequent numbers in the input.
part2 :: String -> Int
part2 = product . map head . take 3 . reverse . largestGroups . parseNumbers

-- | One number per line.
parseNumbers :: String -> [Int]
parseNumbers = map read . lines

-- | Groups of equal numbers, largest group first.
largestGroups :: [Int] -> [[Int]]
largestGroups = reverse . sortOn length . group . sort
