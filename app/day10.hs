{-# LANGUAGE StrictData #-}
module Main(main) where

import AoC (applyInput, Parser)
import Data.Array (Array, array, (!), bounds, inRange)
import Text.Megaparsec.Char (char, newline, space)
import Text.Megaparsec (choice, sepEndBy1, some)
import Data.Bifunctor (second, first)
import qualified Data.HashSet as Set
import Data.Function ((&))


type Coord = (Int, Int)
type Region = Array Coord Tile
data Tile = Crystal| Path | Shelter deriving (Show, Eq, Ord)


bfs :: Region -> [Coord] -> Int
bfs region rPos0 = doBfs 0 (Set.singleton rPos0) (Set.singleton rPos0)
  where
    doBfs :: Int -> Set.HashSet [Coord] -> Set.HashSet [Coord] -> Int
    doBfs n visited next
        | null next = error "no solution"
        | any (\posList -> all ((==Shelter) . (region !)) posList) next = n
        | otherwise =
            let newNext = foldl' (\acc pos -> Set.union (genNext visited pos) acc) Set.empty next
            in doBfs (n + 1) (Set.union visited newNext) newNext

    genNext :: Set.HashSet [Coord] -> [Coord] -> Set.HashSet [Coord]
    genNext visited posList =
        applyMove posList <$> [first (+1), first (subtract 1), second (+1), second (subtract 1)]
        & filter (\pList -> not (pList `Set.member` visited))
        & Set.fromList

    applyMove posList f = tryMove f <$> posList

    tryMove f pos =
        let newPos = f pos in
            if bounds region `inRange` newPos && region ! newPos /= Crystal
                then newPos
                else pos


solveP2 :: [([Coord], Region)] -> Int
solveP2 = product . map solve
  where
    solve (robots, region) = bfs region robots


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