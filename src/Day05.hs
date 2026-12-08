module Day05 (part1, part2) where

import Numeric (showOct)
import Data.List (nub)
import Control.Monad (replicateM)
import qualified Data.Set as Set

data Button = Bksp | Oct | App Int | Mult Int | Div Int | Replace Int Int
    deriving Show

parseLine :: String -> [Button]
parseLine = map parseButton . words

parseButton :: String -> Button
parseButton "[bksp]" = Bksp
parseButton "[oct]" = Oct
parseButton ['[', a, ']'] = App (read [a])
parseButton ['[', '*', a, ']'] = Mult (read [a])
parseButton ['[', '/', b, ']'] = Div (read [b])
parseButton ['[', a, '-', '>', b, ']'] = Replace (read [a]) (read [b])
parseButton s = error ("unknown button: " ++ s)
-- $> [parseButton btn | btn <- words "[9] [*9] [/2] [1->9] [oct] [bksp]"]

pressButton :: Int -> Button -> Int
pressButton display Bksp = read (init ('0':display'))
    where
        display' = show display
pressButton display Oct = read (showOct display "")
pressButton display (App a) = display * 10 + a
pressButton display (Mult a) = display * a
pressButton display (Div a) = div display a
pressButton display (Replace a b) = read ( map (\c -> if c == a' then b' else c) display' )
    where
        a' = head (show a)
        b' = head (show b)
        display' = show display

pressButtonSafe :: Int -> Button -> Int
pressButtonSafe display button
    | newDisplay > 9999 = display
    | otherwise         = newDisplay
    where
        newDisplay = pressButton display button

cookTime :: [Button] -> Int
cookTime = foldl pressButton 0

permsRepUpTo :: Int -> [a] -> [[a]]
permsRepUpTo k xs = concatMap (`replicateM` xs) [1 .. k]

part1 :: String -> Int
part1 = sum . nub . map cookTime . permsRepUpTo 3 . parseLine

part2 :: String -> Int
part2 = solve2 . parseLine

solve2 :: [Button] -> Int
solve2 buttons = sum $ visit Set.empty 0
    where
        visit :: Set.Set Int -> Int -> Set.Set Int
        visit visited next
            | Set.member next visited = visited
            | otherwise = foldl (\v b -> visit v (pressButtonSafe next b)) (Set.insert next visited) buttons
