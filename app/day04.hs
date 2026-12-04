module Main(main) where

import AoC                  (applyInput, groupsOf)
import Data.Function        ((&))
import Data.List            (find, group, transpose)
import Data.Maybe           (fromMaybe)
import Text.Megaparsec      (oneOf, sepEndBy1, some)
import Text.Megaparsec.Char (newline)


solve :: String -> Int
solve s = fromMaybe (error "solve should never reach this") (find isSolvable [1..])
  where
    isSolvable i =
        groupsOf i s
        & transpose
        & all joinable

    joinable = (<2) . length . group . filter (/='?')


solveP2 :: [String] -> Int
solveP2 = solve . concat


solveP1 :: [String] -> Int
solveP1 = sum . map solve


main :: IO ()
main = applyInput (barcodeP `sepEndBy1` newline) solveP1 solveP2
  where
    barcodeP = some (oneOf "roygbv?")