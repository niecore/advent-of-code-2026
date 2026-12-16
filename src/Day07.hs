module Day07 (part1, part2) where

import qualified Data.Map as Map

import Parsing
import Data.Char (isAlpha)

type Name = String
data Position = PosAbsolute Point | PosRelative Point Name | PosInBetween Name Name
    deriving Show

parseLine :: String -> (Name, Position)
parseLine s = case readP_to_S (parseAbs +++ parseRel +++ parseBetween <* eof) s of
  [(x, "")] -> x
  _         -> error ("bad line: " ++ s)
  where
      -- KJH is at 14664,19391
      parseAbs = (,) <$> munch1 isAlpha <* string " is at " <*> (PosAbsolute <$> point)
      -- HVKSHT is -82,+99 from HKFDJW
      parseRel = (,) <$> munch1 isAlpha <* string " is " <*> (PosRelative <$> point <* string " from " <*> munch1 isAlpha)
      -- DFHD is between FDMBHC and TKC
      parseBetween = (,) <$> munch1 isAlpha <* string " is between " <*> (PosInBetween <$> munch1 isAlpha <* string " and " <*> munch1 isAlpha)

type Instructions = Map.Map Name Position
parse :: String -> Instructions
parse = Map.fromList . map parseLine . lines

addP :: Point -> Point -> Point
addP (Point ax ay) (Point bx by) = Point (ax + bx) (ay + by)
divP :: Point -> Point -> Point
divP (Point ax ay) (Point bx by) = Point (ax - (ax - bx) `div` 2) (ay - (ay - by) `div` 2)

find :: Instructions -> Position -> Point
find _instructions (PosAbsolute p) = p
find instructions (PosRelative p a) = addP p (findName instructions a)
find instructions (PosInBetween a b) = divP (findName instructions a) (findName instructions b)

-- Look up a name and resolve it
findName :: Instructions -> Name -> Point
findName instructions name = find instructions (instructions Map.! name)

part1 :: String -> Point
part1 input = find instructions (instructions Map.! "SHOVEL")
    where
        instructions = parse input

part2 :: String -> Point
part2 input = findName instructions "X"
    where
        instructions = parse input
