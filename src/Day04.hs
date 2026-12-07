module Day04 (part1, part2) where

import Data.Maybe (fromMaybe)
import Data.List (transpose, find)

part1 :: String -> Int
part1 = sum . map minPeriod . lines

part2 :: String -> Int
part2 = minPeriod . concat . lines

minPeriod :: String -> Int
minPeriod s = fromMaybe (length s) (find (consistent s) [1 .. length s])

chunksOf :: Int -> String -> [String]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

groupByNth :: Int -> String -> [String]
groupByNth n = transpose . chunksOf n

consistent :: String -> Int -> Bool
consistent input k = all sameCharOrWildcard (groupByNth k input)

sameCharOrWildcard :: String -> Bool
sameCharOrWildcard = allSame . filter (/= '?')

allSame :: String -> Bool
allSame []     = True
allSame (x:xs) = all (== x) xs
