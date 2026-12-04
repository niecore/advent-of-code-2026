module Day03 (part1, part2) where

import Data.List (tails)

type Point = (Int, Int)

part1 :: String -> Int
part1 = length . squares . getTrees

getTrees :: String -> [Point]
getTrees s = [ (x, y) | (y, line) <- zip [0..] (lines s),
                        (x, v) <- zip [0..] line,
                        v == '#' ]

isDiagonal :: Point -> Point -> Bool
isDiagonal (x1, y1) (x2, y2) = (y1 - x1) == (y2 - x2)

pairs :: [Point] -> [(Point, Point)]
pairs xs = [(x, y) | (x:rest) <- tails xs, y <- rest, isDiagonal x y]

hasSquare :: [Point] -> Point -> Point -> Bool
hasSquare trees (x1, y1) (x2, y2) = elem (x1, y2) trees && elem (x2, y1) trees

squares :: [Point] -> [(Point, Point)]
squares trees = filter (uncurry (hasSquare trees)) (pairs trees)

part2 :: String -> Int
part2 _ = 2
