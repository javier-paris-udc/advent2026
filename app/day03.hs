module Main(main) where

import AoC                  (Parser, applyInput)
import Data.Array.Unboxed   (UArray, (!?), (!), array, bounds, indices, inRange)
import Data.Bifunctor       (second)
import Data.List            (tails)
import Text.Megaparsec      (many, oneOf, sepEndBy1)
import Text.Megaparsec.Char (newline)

type Coord = (Int, Int)
type Forest = UArray Coord Bool


checkSqs :: Forest -> [Coord] -> Int
checkSqs _ [] = 0
checkSqs forest ((x, y) : trees) =
    length $ filter isSquare $ filter ((>y) . snd) trees
  where
    forestRange = bounds forest

    isSquare (x2, y2) =
        let difx = x2 - x
            dify = y2 - y
            lr = (x + dify + difx, y + dify - difx)
            ll = (x + dify, y - difx)
        in inRange forestRange lr && forest ! lr
        && inRange forestRange ll && forest ! ll


solveP2 :: Forest -> Int
solveP2 forest = sum $ map (checkSqs forest) (tails trees)
  where
    trees = filter (forest !) $ indices forest


solveP1 :: Forest -> Int
solveP1 forest =
    sum $ map (countSquares 1) $ filter (forest !) $ indices forest
  where
    countSquares i (x, y) =
        case forest !? (x + i, y + i) of
            Just sq ->
                if sq && forest ! (x + i, y) && forest ! (x, y + i)
                    then 1 + countSquares (i + 1) (x, y)
                    else countSquares (i + 1) (x, y)
            Nothing ->
                0


boardP :: Parser Forest
boardP = do
    rows <- many (oneOf ".#") `sepEndBy1` newline
    let numbered = [((x, y), v) | (x, r) <- zip [0..] rows, (y, v) <- zip [0..] r]
        board    = map (second (== '#')) numbered
        sizex    = maximum $ map (fst . fst) board
        sizey    = maximum $ map (snd . fst) board
    return $ array ((0, 0), (sizex, sizey)) board


main :: IO ()
main = applyInput boardP solveP1 solveP2
