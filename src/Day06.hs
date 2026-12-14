module Day06 (part1, part2) where

import Data.List.Split (splitOn)

import qualified Data.Map as Map
import qualified Data.Set as Set

type Id = Int
type Adjacency = Map.Map Id [Id]
newtype Directed = Directed Adjacency
newtype Undirected = Undirected Adjacency

data Flood = Flood
  { frontier :: Adjacency  -- reached in the last step
  , dry      :: Adjacency  -- not reached yet
  }

part1 :: String -> Int
part1 = findMiddle . undirected . parse

part2 :: String -> Int
part2 _ = 0

parse :: String -> Directed
parse = Directed . Map.fromList . map parseLine . lines

parseLine :: String -> (Id, [Id])
parseLine line = (read first, map read (splitOn "," rest))
  where
    [first, rest] = splitOn "-" line


undirected :: Directed -> Undirected
undirected (Directed g) = Undirected $ Map.map (Set.toList . Set.fromList) $
  Map.fromListWith (++) [ e | (a, bs) <- Map.toList g, b <- bs, e <- [(a, [b]), (b, [a])] ]


fill :: Flood -> Flood
fill (Flood front rest) = Flood
    { frontier = Map.restrictKeys rest toBeFlooded
    , dry      = Map.withoutKeys  rest toBeFlooded
    }
    where
        toBeFlooded = foldMap Set.fromList front

findMiddle :: Undirected -> Id
findMiddle (Undirected g) = case Map.keys (dry final) of
    [middle] -> middle
    _        -> error "expected exactly one middle got multiple"
    where
        -- find start of flooding in the corners (length max 2). Everything else is in the other map
        (corners, others) = Map.partition ((<= 2) . length) g
        -- fill until only one field left (this must be the middle)
        done f = Map.size (dry f) <= 1
        final = until done fill (Flood corners others)
