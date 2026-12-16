module Day06 (part1, part2, Grid (..)) where

import Data.List.Split (splitOn)
import Data.List (tails, find, intercalate)

import qualified Data.Map as Map
import qualified Data.Set as Set

type Id = Int
type Pos = (Int, Int)
type Distance = Int
type Adjacency = Map.Map Id [Id]
newtype Directed = Directed Adjacency
newtype Undirected = Undirected Adjacency

data Flood = Flood
  { frontier :: Adjacency  -- reached in the last step
  , dry      :: Adjacency  -- not reached yet
  }

part1 :: String -> Int
part1 = findMiddle . undirected . parse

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

getGrid :: Undirected -> Grid
getGrid (Undirected g) = Grid coordinateSystem
    where
        -- pick 4 corners
        [a, b, c, d] = Map.keys . Map.take 4 . Map.filter ((<= 2) . length) $ g

        -- ids reached in each flood step: index 0 = start, 1 = its neighbours, ...
        layers :: Flood -> [[Id]]
        layers = map (Map.keys . frontier)
            . takeWhile (not . Map.null . frontier)
            . iterate fill

        floodToMap :: [[Id]] -> Map.Map Id Distance
        floodToMap dx = Map.fromList [ (index, dd) | (layer, dd) <- zip dx [0..], index <- layer]

        -- distance from one corner to every node
        distance :: Id -> Map.Map Id Distance
        distance corner = floodToMap . layers $ Flood (Map.restrictKeys g (Set.singleton corner)) (Map.delete corner g)

        -- side length of the grid: shortest distance between two corners
        w :: Distance
        w = minimum (map (\(c1, c2) -> (distance c1) Map.! c2) [(x, y) | (x:rest) <- tails [a,b,c,d], y <- rest])

        -- todo get target corners
        (cornerA, cornerB) = (a, b)

        coordinateSystem :: Map.Map Id Pos
        coordinateSystem = Map.intersectionWith (getCoords w) (distance cornerA) (distance cornerB)

        -- solve to x,y cords based on manhatten distances from corners
        getCoords :: Distance -> Distance -> Distance -> Pos
        getCoords width dA dB = ((dA - dB + width) `div` 2, (dA + dB - width) `div` 2)

orientateGrid :: Grid -> Grid -> [Grid]
orientateGrid target current = [ shiftToReference target (f current) | f <- orientations ]
    where
        rotateG :: Grid -> Grid
        rotateG (Grid g) = Grid (Map.map (\(x,y) -> (-y, x)) g)

        flipG :: Grid -> Grid
        flipG (Grid g) = Grid (Map.map (\(x,y) -> (-x, y)) g)

        orientations :: [Grid -> Grid]
        orientations = [
            id,
            rotateG,
            rotateG . rotateG,
            rotateG . rotateG . rotateG,
            flipG,
            rotateG . flipG,
            rotateG . rotateG . flipG,
            rotateG . rotateG . rotateG . flipG]

        shiftToReference :: Grid -> Grid -> Grid
        shiftToReference (Grid target) (Grid g)  = Grid (Map.map (\(x,y) -> (x+ox, y+oy)) g)
            where
                (label, reference@(rx,ry)) = Map.findMin target
                current :: Pos
                current@(cx,cy) = g Map.! label
                offset :: Pos
                offset@(ox,oy) = (rx - cx, ry - cy)

        valid :: Grid -> Grid -> Bool
        valid (Grid targets) (Grid g)  = all (\(k, v) -> g Map.! k == v) (Map.toList targets)

findGrid :: [Grid] -> Grid -> Maybe (Bool, Grid)
findGrid grids target = find (\(fits, g) -> fits == True) (map (\g -> (valid target g, g)) grids)
    where
        valid :: Grid -> Grid -> Bool
        valid (Grid targets) (Grid g)  = all (\(k, v) -> g Map.! k == v) (Map.toList targets)

solveExample g = case findGrid (orientateGrid exampleTarget g) exampleTarget of
    Just (_, Grid (s)) -> s Map.! 7
    where
    exampleTarget = Grid (Map.fromList [(1,(11,20)),(2,(10,22)),(3,(12,20))])

part2 :: String -> Pos
part2 s = case findGrid (orientateGrid targetCords grid) targetCords of
    Just (_, Grid (found)) -> found Map.! targetId
    Nothing -> error "could not find grid"
    where
        grid = getGrid . undirected $ parse s
        targetCords = Grid (Map.fromList [(1,(47,30)),(2,(29,59)),(3,(56,35))])
        targetId = 2026

-- | Node ids placed on the coordinate grid.
--   'show' draws the grid row by row; empty cells show as '.'.
newtype Grid = Grid (Map.Map Id Pos)

instance Show Grid where
  -- lists of grids: no brackets/commas, blank line between grids
  showList grids rest = intercalate "\n" (map show grids) ++ rest

  show (Grid positions)
    | Map.null positions = ""
    | otherwise          = unlines (header : separator : rows)
    where
      entries = Map.toList positions
      grid    = Map.fromList [ (p, v) | (v, p) <- entries ]
      xs      = map (fst . snd) entries
      ys      = map (snd . snd) entries
      xRange  = [minimum xs .. maximum xs]
      yRange  = [minimum ys .. maximum ys]
      -- column width fits both the ids and the x coordinates
      width   = maximum (map (length . show . fst) entries ++ map (length . show) xRange)
      yWidth  = maximum (map (length . show) yRange)
      cell p  = maybe "." show (Map.lookup p grid)
      padTo n s = replicate (n - length s) ' ' ++ s
      line ys' cells = padTo yWidth ys' ++ " | " ++ unwords (map (padTo width) cells)
      header    = line "" (map show xRange)
      separator = replicate yWidth '-' ++ "-+-" ++ replicate ((width + 1) * length xRange - 1) '-'
      rows      = [ line (show y) [ cell (x, y) | x <- xRange ] | y <- yRange ]
