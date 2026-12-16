module Main (main) where

import Data.Maybe (fromMaybe)
import Data.Typeable (Typeable, cast)
import System.Environment (getArgs)
import Text.Printf (printf)

import qualified Day01
import qualified Day02
import qualified Day03
import qualified Day04
import qualified Day05
import qualified Day06
import qualified Day07

-- Add every new day here
solve :: Int -> Maybe (String -> String, String -> String)
solve 1 = parts Day01.part1 Day01.part2
solve 2 = parts Day02.part1 Day02.part2
solve 3 = parts Day03.part1 Day03.part2
solve 4 = parts Day04.part1 Day04.part2
solve 5 = parts Day05.part1 Day05.part2
solve 6 = parts Day06.part1 Day06.part2
solve 7 = parts Day07.part1 Day07.part2
solve _ = Nothing

-- Wrap a day's parts so each can return any showable type
parts :: (Show a, Typeable a, Show b, Typeable b)
      => (String -> a) -> (String -> b) -> Maybe (String -> String, String -> String)
parts p1 p2 = Just (display . p1, display . p2)

-- Strings are printed as-is (no quotes), everything else via show
display :: (Show a, Typeable a) => a -> String
display x = fromMaybe (show x) (cast x)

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
      printf "Part 1: %s\n" (p1 input)
      printf "Part 2: %s\n" (p2 input)
