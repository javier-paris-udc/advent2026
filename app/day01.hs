module Main (main) where

import           AoC                  (applyInput, intP)
import           Data.List            (sort, sortOn)
import qualified Data.List.NonEmpty   as NE
import           Data.Ord             (Down(Down))
import           Text.Megaparsec      (sepEndBy1)
import           Text.Megaparsec.Char (space)


solve :: Ord b => (NE.NonEmpty Int -> b) -> [Int] -> Int
solve ord = product . map NE.head . take 3 . sortOn ord . NE.group . sort


main :: IO ()
main = applyInput (intP `sepEndBy1` space) (solve (Down . length)) (solve length)
