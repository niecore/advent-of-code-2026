module Day02 (part1, part2) where

import Data.List (elemIndex, delete, maximumBy)
import Data.Maybe (fromJust)
import Data.Ord (comparing)

part1 :: String -> Int
part1 = snd . foldl  (\(position, total_distance) x -> (x, total_distance + distance position x)) ('r', 0)

distance :: Char -> Char -> Int
distance from to
  | from == to = length colors
  | otherwise  = (idx to - idx from) `mod` length colors
  where
    -- red (r), orange (o), yellow (y), green (g), blue (b), and violet (v)
    colors = "roygbv"
    idx c  = fromJust (elemIndex c colors)

part2 :: String -> Int
part2 input = reduce input 'r' 0
-- $> part2 "rybryb"

faraway :: Char -> String -> (Char, Int)
faraway from = maximumBy (comparing snd) . map (\x -> (x, distance from x))
-- $> faraway 'r' "obbvb"

reduce :: String -> Char -> Int -> Int
reduce [] _ acc = acc
reduce rest current acc = reduce (delete next rest) next (acc + d)
    where
        (next, d) = faraway current rest
-- $> reduce "obbvb" ('r', 1)
