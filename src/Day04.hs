module Day04 (part1, part2) where

import Data.Maybe (mapMaybe)

colors :: [Char]
colors = "roygbv"

part1 :: String -> Int
part1 = sum . map length . mapMaybe solve . lines

-- | checkPattern input currentPattern fullPattern
-- Is the input fullPattern repeated over and over? '?' in the input matches anything.
checkPattern :: String -> String -> String -> Maybe String
checkPattern [] _ fullPattern = Just fullPattern
-- an empty pattern can never match
checkPattern _ [] [] = Nothing
-- retry with same full pattern if it's fully used
checkPattern input [] fullPattern = checkPattern input fullPattern fullPattern
checkPattern (x:xs) (p:ps) fullPattern
    -- current position matches (or is a '?'), go DEEPER
    | x == p || x == '?' = checkPattern xs ps fullPattern
    | otherwise = Nothing
-- $> checkPattern "r?b" "rgb" "rgb"

-- | Breadth-first search over patterns, shortest first.
-- The queue holds (pattern so far, barcode left to turn into pattern).
solve :: String -> Maybe String
solve barcode = go [("", barcode)]
    where
        check :: String -> Maybe String
        check = checkPattern barcode []

        next :: String -> Char -> [String]
        next pattern '?' = [pattern ++ [c] | c <- colors]
        next pattern x = [pattern ++ [x]]

        go :: [(String, String)] -> Maybe String
        go [] = Nothing
        go ((pattern, leftToMatch) : queue)
            | Just good <- check pattern = Just good
            | (current : rest) <- leftToMatch =
                go (queue ++ [(p, rest) | p <- next pattern current])
            | otherwise = go queue
-- $> solve "?g???"

part2 :: String -> Int
part2 = maybe 0 length . solve . concat . lines
