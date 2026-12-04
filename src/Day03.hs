module Day03 (part1, part2) where

import Data.Sequence (mapWithIndex, fromList)
import Control.Monad (join)
import Data.Foldable (toList)
import Data.List (permutations, sort, nub, subsequences)

perms k xs = concatMap permutations [s | s <- subsequences xs, length s == k]

part1 :: String -> Int
part1 = length . getSquares

getSquares = filter isSquare . nub . map toArea . map sort .  perms 4 . getTrees
-- $> getSquares "#..#\n.##.\n.##.\n#..#\n"
--  getSquares "#...#\n.....\n.....\n.....\n#...#\n"

isSquare :: ((Int, Int), (Int, Int), (Int, Int), (Int, Int)) -> Bool
isSquare ((x1, y1), (x2, y2), (x3, y3), (x4, y4)) = x1 == x2 && x3 == x4 && y1 == y3 && y2 == y4 && (y1 - x1) == (y4 - x4)

toArea :: [(Int, Int)] -> ((Int, Int), (Int, Int), (Int, Int), (Int, Int))
toArea [a, b, c, d] = (a,b,c,d)

-- returns an array of square matching trees
getSquare :: [(Int, Int, Char)] -> (Int, Int, Char) -> [(Int, Int, Char)]
getSquare trees tree = filter (\ _ -> True) trees

cordinates = toList . join .  mapWithIndex (\idx line -> (mapWithIndex (\idy e -> (idy, idx, e)) $ fromList line )) . fromList . lines
-- $> cordinates "#...#\n.....\n.....\n.....\n#...#\n"

getTrees = map (\(x, y, _) -> (x,y)) . filter (\(_, _, x) -> x == '#') . cordinates
-- $> getTrees "#...#\n.....\n.....\n.....\n#...#\n"
part2 :: String -> Int
part2 _ = 0
