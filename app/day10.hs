{-# LANGUAGE StrictData #-}
module Main(main) where

import           AoC                  (Parser, applyInput)
import           Data.Array           (Array, (!), array, assocs, bounds, inRange)
import           Data.Bifunctor       (first, second)
import           Data.Function        ((&))
import qualified Data.HashSet         as S
import qualified Data.HashMap.Strict  as M
import qualified Data.Heap            as H
import           Text.Megaparsec      (choice, sepEndBy1, some)
import           Text.Megaparsec.Char (char, newline, space)


type Coord = (Int, Int)
type Region = Array Coord Tile
data Tile = Crystal| Path | Shelter deriving (Show, Eq, Ord)


moves :: [Coord -> Coord]
moves = [first (+1), first (subtract 1), second (+1), second (subtract 1)]


aStar :: [Coord] -> Region -> M.HashMap Coord Int -> Int
aStar robots0 region distanceMap =
    doAStar (H.singleton (H.Entry (maxDist robots0) (0, robots0))) S.empty
  where
    maxDist robots = maximum $ map (distanceMap M.!) robots

    doAStar heap visited
        | null heap = error "no solution"
        | all (\p -> region ! p == Shelter) robots = cost
        | robots `S.member` visited = doAStar (H.deleteMin heap) visited
        | otherwise =
            let newRobotPosList =
                    applyMove robots <$> moves
                    & filter (\pList -> not (pList `S.member` visited))
                newHeap = foldl' (\h pList -> H.insert (H.Entry (cost + 1 + maxDist pList) (cost + 1, pList)) h)
                                 heap
                                 newRobotPosList
                newVisited = S.insert robots visited
            in doAStar newHeap newVisited
      where
        (cost, robots) = H.payload $ H.minimum heap

    applyMove posList f = tryMove f <$> posList

    tryMove f pos =
        let newPos = f pos in
            if bounds region `inRange` newPos && region ! newPos /= Crystal
                then newPos
                else pos


buildDistanceMap :: Region -> Coord -> M.HashMap Coord Int
buildDistanceMap region shelter = distance 1 (M.singleton shelter 0) (S.singleton shelter)
  where
    distance n m front
        | null front = m
        | otherwise =
            let newFront
                    = moves <*> S.toList front
                    & S.fromList
                    & S.filter (\pos -> not (M.member pos m)
                                       && bounds region `inRange` pos
                                       && region ! pos /= Crystal)
                newMap = foldr (\pos macc -> M.insert pos n macc) m newFront
            in distance (n + 1) newMap newFront


solve :: ([Coord] -> Region -> M.HashMap Coord Int -> Int) -> [([Coord], Region)] -> Int
solve doSolve = product . map solveRegion
  where
    solveRegion (robots, region) =
        let shelters = map fst $ filter ((==Shelter) . snd) $ assocs region
            distanceMap = M.unions $ buildDistanceMap region <$> shelters
        in doSolve robots region distanceMap


solveP2 :: [([Coord], Region)] -> Int
solveP2 =
    solve aStar


solveP1 :: [([Coord], Region)] -> Int
solveP1 =
    solve (\robots region distanceMap -> sum $ map (\r -> aStar [r] region distanceMap) robots)


regionP :: Parser ([Coord], Region)
regionP = do
    rows <- some tileP `sepEndBy1` newline
    let indexed = [((x, y), t) | (row, x) <- zip rows [0..], (y, t) <- zip [0..] row]
        sizeX = maximum $ map (fst . fst) indexed
        sizeY = maximum $ map (snd . fst) indexed
        robots = map fst $ filter ((=='@') . snd) indexed
        indexedTiles = map (second toTile) indexed
    return (robots, array ((0, 0), (sizeX, sizeY)) indexedTiles)
  where
    tileP = choice
        [char '#'
        ,char '.'
        ,char 'S'
        ,char '@'
        ]

    toTile c = case c of
        '#' -> Crystal
        '.' -> Path
        'S' -> Shelter
        _   -> Path


main :: IO ()
main = applyInput (regionP `sepEndBy1` space) solveP1 solveP2