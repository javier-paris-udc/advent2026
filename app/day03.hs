module Main(main) where

import AoC (Parser, applyInput)
import Data.Array.Unboxed (UArray, array, indices, (!?), (!))
import Text.Megaparsec (many, oneOf, sepEndBy1)
import Text.Megaparsec.Char (newline)
import Data.Bifunctor (second)

type Coord = (Int, Int)
type Forest = UArray Coord Bool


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
main = applyInput boardP solveP1 (const '-')
