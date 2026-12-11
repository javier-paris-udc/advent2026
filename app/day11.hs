module Main(main) where

import AoC (applyInput, lexeme, symbol, intP)
import Text.Megaparsec (sepEndBy1, optional, choice, MonadParsec (try))
import Text.Megaparsec.Char (newline)
import qualified Data.HashSet as Set
import qualified Data.Sequence as Seq
import Debug.Trace (traceShow)
import Data.List (sort)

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


runBack :: Seq.Seq (Int, Int) -> Inst -> Seq.Seq (Int, Int)
runBack iSeq i = case i of
    Add v cond ->
        let newSet = Set.filter (check cond) $ Set.map (subtract v) numSet
            filteredSet = Set.filter (not . check cond) numSet
        in Set.union newSet filteredSet
    Sub v cond ->
        let newSet = Set.filter (check cond) $ Set.map (v-) numSet
            filteredSet = Set.filter (not . check cond) numSet
        in Set.union newSet filteredSet


solveP2 :: [Inst] -> Int
solveP2 =  sum . fmap intervalLen . foldl' runBack (Seq.singleton (2026, 2026)) . reverse


solveP1 :: [Inst] -> Int
solveP1 = foldl' run 2026


main :: IO ()
main = applyInput (instP `sepEndBy1` newline) solveP1 solveP2
  where
    instP = do
        inst <- choice
                   [try $ symbol "acc" >> symbol "=" >> symbol "acc" >> symbol "+" >> Add <$> lexeme intP
                   ,try $ symbol "acc" >> symbol "=" >> Sub <$> lexeme intP <* symbol "-" <* symbol "acc"
                   ]
        cond <- optional (symbol "if" >> symbol "acc" >> condP)
        return $ inst cond

    condP = choice [symbol "<" >> Lt <$> intP, symbol ">" >> Gt <$> intP]
