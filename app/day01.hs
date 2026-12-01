module Main (main) where

import           AoC                  (applyInput, intP)
import           Data.List            (sort, sortOn)
import qualified Data.List.NonEmpty   as NE
import           Text.Megaparsec      (sepEndBy1)
import           Text.Megaparsec.Char (space)


solveP2 :: [Int] -> Int
solveP2 = product . map NE.head . take 3 . sortOn length . NE.group . sort


solveP1 :: [Int] -> Int
solveP1 = product . map NE.head . take 3 . reverse . sortOn length . NE.group . sort


main :: IO ()
main = applyInput (intP `sepEndBy1` space) solveP1 solveP2
