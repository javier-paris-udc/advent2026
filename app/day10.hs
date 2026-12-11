{-# LANGUAGE StrictData #-}
module Main(main) where

import AoC (applyInput, Parser)
import Data.Array (Array, array, (!), bounds, inRange, assocs)
import Text.Megaparsec.Char (char, newline, space)
import Text.Megaparsec (choice, sepEndBy1, some)
import Data.Bifunctor (second, first)
import qualified Data.HashSet as S
import qualified Data.HashMap.Strict as M
import qualified Data.Heap as H
import Data.Function ((&))


type Coord = (Int, Int)
type Region = Array Coord Tile
data Tile = Crystal| Path | Shelter deriving (Show, Eq, Ord)

moves :: [Coord -> Coord]
moves = [first (+1), first (subtract 1), second (+1), second (subtract 1)]


bfs :: Region -> [Coord] -> Int
bfs region rPos0 = doBfs 0 (S.singleton rPos0) (S.singleton rPos0)
  where
    doBfs :: Int -> S.HashSet [Coord] -> S.HashSet [Coord] -> Int
    doBfs n visited next
        | null next = error "no solution"
        | any (\posList -> all ((==Shelter) . (region !)) posList) next = n
        | otherwise =
            let newNext = foldl' (\acc pos -> S.union (genNext visited pos) acc) S.empty next
            in doBfs (n + 1) (S.union visited newNext) newNext

    genNext :: S.HashSet [Coord] -> [Coord] -> S.HashSet [Coord]
    genNext visited posList =
        applyMove posList <$> moves
        & filter (\pList -> not (pList `S.member` visited))
        & S.fromList

    applyMove posList f = tryMove f <$> posList

    tryMove f pos =
        let newPos = f pos in
            if bounds region `inRange` newPos && region ! newPos /= Crystal
                then newPos
                else pos


aStar :: [Coord] -> Region -> M.HashMap Coord Int -> Int
aStar robots0 region distanceMap =
    doAstar (H.singleton (H.Entry (distances robots0) robots0)) (S.singleton robots0)
  where
    distances robots = sum $ map (distanceMap M.!) robots

    doAStar heap visited
        | null heap = error "no solution"
        | otherwise = case H.payload $ H.minimum heap of
            robots -> undefined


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


solveP2 :: [([Coord], Region)] -> Int
solveP2 = product . map solve
  where
    solve (robots, region) =
        let shelters = map fst $ filter ((==Shelter) . snd) $ assocs region
            distanceMap = M.unions $ buildDistanceMap region <$> shelters
        in aStar robots region distanceMap


solveP1 :: [([Coord], Region)] -> Int
solveP1 =  product . map solve
  where
    solve (robots, region) = sum $ map (bfs region . (:[])) robots


regionP :: Parser ([Coord], Region)
regionP = do
    rows <- some tileP `sepEndBy1` newline
    let indexed = [((x, y), t) | (row, x) <- zip rows [0..], (y, t) <- zip [0..] row]
        sizeX = maximum $ map (fst . fst) indexed
        sizeY = maximum $ map (snd . fst) indexed
        robots = map fst $ filter ((=='@') . snd) indexed
        indexedTiles = map (second toTile) indexed
    return $ (robots, array ((0, 0), (sizeX, sizeY)) indexedTiles)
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