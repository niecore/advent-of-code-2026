module Main (main) where

import System.Environment (getArgs)
import Text.Printf (printf)

import qualified Day01
import qualified Day02
import qualified Day03
import qualified Day04
import qualified Day05
import qualified Day06

-- Add every new day here
solve :: Int -> Maybe (String -> Int, String -> Int)
solve 1 = Just (Day01.part1, Day01.part2)
solve 2 = Just (Day02.part1, Day02.part2)
solve 3 = Just (Day03.part1, Day03.part2)
solve 4 = Just (Day04.part1, Day04.part2)
solve 5 = Just (Day05.part1, Day05.part2)
solve 6 = Just (Day06.part1, Day06.part2)
solve _ = Nothing

main :: IO ()
main = do
  args <- getArgs
  case args of
    [d]            -> run (read d) ""
    [d, "example"] -> run (read d) ".example"
    _              -> putStrLn "usage: cabal run aoc -- <day> [example]"

run :: Int -> String -> IO ()
run day suffix =
  case solve day of
    Nothing -> printf "Day %d is not solved yet\n" day
    Just (p1, p2) -> do
      input <- readFile (printf "inputs/day%02d%s.txt" day suffix)
      printf "Part 1: %d\n" (p1 input)
      printf "Part 2: %d\n" (p2 input)
