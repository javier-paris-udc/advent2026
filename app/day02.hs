module Main(main) where

import AoC             (applyInput)
import Data.Maybe      (catMaybes)
import Data.List       (elemIndex, sortBy)
import Text.Megaparsec (many, oneOf)


solveP2 :: [Int] -> Int
solveP2 = solveP1 . sortBy orderMaxDistance
  where
    orderMaxDistance a b
        | a == b = EQ
        | a == 0 = LT
        | b == 0 = GT
        | otherwise = compare b a


solveP1 :: [Int] -> Int
solveP1 insts = foldl' nextPos 0 insts
  where
    nextPos pos next
        | pos `mod` 6 == next = pos + 6
        | otherwise = pos + (next - pos `mod` 6 + 6) `mod` 6


main :: IO ()
main = applyInput (toInt <$> many (oneOf "roygbv")) solveP1 solveP2
  where
    toInt s = catMaybes (fmap (\c -> elemIndex c "roygbv") s)