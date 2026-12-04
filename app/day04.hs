module Main(main) where

import AoC                  (applyInput)
import Data.Function        ((&))
import Data.List            (find, group, tails)
import Data.Maybe           (fromMaybe)
import Text.Megaparsec      (oneOf, sepEndBy1, some)
import Text.Megaparsec.Char (newline)


solve :: String -> Int
solve s = fromMaybe (error "solve should never reach this") (find isSolvable [1..])
  where
    isSolvable i =
        take i (tails s)
        & map (takeEvery i)
        & all joinable

    joinable = (<2) . length . group . filter (/='?')


takeEvery :: Int -> [a] -> [a]
takeEvery _ [] = []
takeEvery i (x:xs) = x : takeEvery i (drop (i-1) xs)


solveP2 :: [String] -> Int
solveP2 = solve . concat


solveP1 :: [String] -> Int
solveP1 = sum . map solve


main :: IO ()
main = applyInput (barcodeP `sepEndBy1` newline) solveP1 solveP2
  where
    barcodeP = some (oneOf "roygbv?")