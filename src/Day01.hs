module Day01 (part1, part2) where

import Data.List (group, sort, sortOn)

part1 :: String -> Int
part1 input = product (map head (group1 (parseIntInput input)))

group1 :: [Int] -> [[Int]]
group1 input = take 3 (reverse (sortOn length (group (sort input))))

parseIntInput :: String -> [Int]
parseIntInput input = map read (lines input)

part2 :: String -> Int
part2 _ = 0
