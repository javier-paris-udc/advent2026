module Main(main) where

import AoC (applyInput, intP)
import qualified Data.IntSet as Set
import Data.Graph (buildG, Graph)
import Text.Megaparsec (sepEndBy1, sepBy1)
import Text.Megaparsec.Char (newline, string)



solveP1 :: Graph -> Int
solveP1 = const 1


main :: IO ()
main = applyInput gridP solveP1 (const '-')
  where
    gridP = do
        edges <- concat <$> (nodeEdgesP `sepEndBy1` newline)
        let allVertex = foldl' (\s (a, b) -> Set.insert b (Set.insert a s)) Set.empty edges
        return $ buildG (Set.findMin allVertex, Set.findMax allVertex) edges

    nodeEdgesP = do
        src <- intP <* string "-"
        dsts <- intP `sepBy1` string ","
        return $ ((src,) <$> dsts) ++ ((,src) <$> dsts)