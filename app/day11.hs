module Main(main) where

import AoC                  (applyInput, intP, lexeme, symbol)
import Data.Bifunctor       (bimap)
import Data.List            (sort)
import Text.Megaparsec      (choice, optional, sepEndBy1, try)
import Text.Megaparsec.Char (newline)


data Cond =
      Gt Int
    | Lt Int
    deriving (Show, Eq)

data Inst
    = Add Int (Maybe Cond)
    | Sub Int (Maybe Cond)
    deriving (Show, Eq)

type Interval = (Int, Int)


check :: Maybe Cond -> Int -> Bool
check cond v = maybe True (\case Gt x -> v > x; Lt x -> v < x) cond


intervalLen :: Interval -> Int
intervalLen (x, y) = y - x + 1


run :: Int -> Inst -> Int
run acc op = case op of
    Add v cond
        | check cond acc -> acc + v
        | otherwise -> acc
    Sub v cond
        | check cond acc -> v - acc
        | otherwise -> acc


takeFrom :: Ord a => a -> [(a, a)] -> [(a, a)]
takeFrom limit l = case l of
    [] -> []
    (a, b):rest
        | b < limit  -> takeFrom limit rest
        | a >= limit -> l
        | otherwise  -> (limit, b) : rest


takeUpTo :: Ord a => a -> [(a, a)] -> [(a, a)]
takeUpTo limit l = case l of
    [] -> []
    (a, b):rest
        | b <= limit -> (a, b) : takeUpTo limit rest
        | a > limit  -> []
        | otherwise  -> [(a, limit)]


fuse :: [(Int, Int)] -> [(Int, Int)] -> [(Int, Int)]
fuse [] l = l
fuse l [] = l
fuse l1@((a1, b1) : r1) l2@((a2, b2) : r2)
    | b1 < a2 = (a1, b1) : fuse r1 l2
    | a1 > b2 = (a2, b2) : fuse l1 r2
    | otherwise = (min a1 a2, max b1 b2) : fuse r1 r2


fuse1 :: [(Int, Int)] -> [(Int, Int)]
fuse1 l = case l of
    [] -> []
    [_] -> l
    (a1, b1) : (a2, b2) : rest
        | b1 + 1 == a2 -> fuse1 ((a1, b2) : rest)
        | a1 == b2 + 1 -> fuse1 ((a2, b1) : rest)
        | b1 < a2 -> (a1, b1) : fuse1 ((a2, b2) : rest)
        | otherwise -> fuse1 ((min a1 a2, max b1 b2) : rest)


runBack :: [(Int, Int)] -> Inst -> [(Int, Int)]
runBack ivals i = case i of
    Add v cond ->
        let shiftedIvals = map (reorder . bimap (subtract v) (subtract v)) ivals
        in case cond of
            Nothing -> shiftedIvals
            Just (Gt lm) -> fuse1 $ fuse (takeFrom (lm + 1) shiftedIvals) (takeUpTo lm ivals)
            Just (Lt lm) -> fuse1 $ fuse (takeUpTo (lm - 1) shiftedIvals) (takeFrom lm ivals)
    Sub v cond ->
        let shiftedIvals = sort $ map (reorder . bimap (v-) (v-)) ivals
        in case cond of
            Nothing -> shiftedIvals
            Just (Gt lm) -> fuse1 $ fuse (takeFrom (lm + 1) shiftedIvals) (takeUpTo lm ivals)
            Just (Lt lm) -> fuse1 $ fuse (takeUpTo (lm - 1) shiftedIvals) (takeFrom lm ivals)
  where
    reorder (a, b)
        | a <= b = (a, b)
        | otherwise = (b, a)


solveP2 :: [Inst] -> Int
solveP2 =  sum . map intervalLen . foldl' runBack [(2026, 2026)] . reverse


solveP1 :: [Inst] -> Int
solveP1 = foldl' run 2026


main :: IO ()
main = applyInput (instP `sepEndBy1` newline) solveP1 solveP2
  where
    instP = do
        inst <-
            choice
                [try $ symbol "acc" >> symbol "=" >> symbol "acc" >> symbol "+" >> Add <$> lexeme intP
                ,try $ symbol "acc" >> symbol "=" >> Sub <$> lexeme intP <* symbol "-" <* symbol "acc"
                ]
        cond <- optional (symbol "if" >> symbol "acc" >> condP)
        return $ inst cond

    condP = choice [symbol "<" >> Lt <$> intP, symbol ">" >> Gt <$> intP]
