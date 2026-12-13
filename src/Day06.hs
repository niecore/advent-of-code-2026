module Day06 (part1, part2) where

import Data.List.Split (splitOn)

import qualified Data.Map as Map
import qualified Data.Set as Set

type Id = Int
type Graph = Map.Map Id [Id]

part1 :: String -> Int
part1 = findMiddle . parse

part2 :: String -> Int
part2 _ = 0

parse :: String -> Graph
parse =  undirected . Map.fromList . map parseLine . lines

parseLine :: String -> (Id, [Id])
parseLine line = (read first, map read (splitOn "," rest))
  where
    [first, rest] = splitOn "-" line


undirected :: Graph -> Graph
undirected g = Map.map (Set.toList . Set.fromList) $
  Map.fromListWith (++) [ e | (a, bs) <- Map.toList g, b <- bs, e <- [(a, [b]), (b, [a])] ]


fill :: (Graph, Graph) -> (Graph, Graph)
fill (flood, clean) = (Map.restrictKeys clean toBeFlooded, Map.withoutKeys clean toBeFlooded)
    where
        toBeFlooded = foldMap Set.fromList flood

findMiddle :: Graph -> Id
findMiddle g = case Map.keys remaining of
    [middle] -> middle
    _        -> error "expected exactly one middle got multiple"
    where
        -- find start of flooding in the corners (length max 2). Everything else is in the other map
        (corners, others) = Map.partition ((<= 2) . length) g
        -- fill until only one field left (this must be the middle)
        done (_, clean) = Map.size clean <= 1
        -- extract the remainings
        (_, remaining) = until done fill (corners, others)
