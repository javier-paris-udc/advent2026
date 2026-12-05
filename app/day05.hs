module Main(main) where

import           AoC                  (applyInput, intP)
import           Data.Char            (chr, ord)
import qualified Data.HashSet         as Set
import qualified Data.HashMap.Strict  as Map
import           Text.Megaparsec      (between, choice, sepEndBy1, try)
import           Text.Megaparsec.Char (space, string)
import           Text.Printf          (printf)


data Button
    = Digit Int
    | Mult Int
    | Div Int
    | Arrow Int Int
    | Oct
    | Bksp
    deriving (Show, Eq, Ord)


press :: Button -> String -> String
press button num =
    case button of
        Digit d -> if num == "0" then show d else num ++ show d
        Mult d -> show (read num * d)
        Div d -> show (read num  `div` d)
        Arrow a b -> map (\x -> if x == digitToChar a then digitToChar b else x) num
        Oct -> printf "%o" (read num :: Int)
        Bksp -> case init num of
            "" -> "0"
            n  -> n
  where
    digitToChar x
        | x >= 0 && x <=9 = chr (ord '0' + x)
        | otherwise = error "not a digit"


getReachable
    :: Map.HashMap String (Maybe Int)
    -> Maybe Int
    -> String
    -> [Button]
    -> Map.HashMap String (Maybe Int)
getReachable m pressesLeft num buttons
    | length num == 4 = newM
    | pressesLeft == Just 0 = newM
    | m Map.!? num >= Just pressesLeft = m
    | otherwise =
        foldl'
            (\macc b -> getReachable macc (pred <$> pressesLeft) (press b num) buttons)
            newM
            buttons
  where
    newM = Map.insertWith max num pressesLeft m


solveP2 :: [Button] -> Int
solveP2 = sum . Set.map read . Map.keysSet . getReachable Map.empty Nothing "0"


solveP1 :: [Button] -> Int
solveP1 = sum . Set.map read . Map.keysSet . getReachable Map.empty (Just 3) "0"


main :: IO ()
main = applyInput (buttonP `sepEndBy1` space) solveP1 solveP2
  where
    buttonP = choice
        [try $ between (string "[")  (string "]") (Digit <$> intP)
        ,try $ between (string "[*") (string "]") (Mult <$> intP)
        ,try $ between (string "[/") (string "]") (Div <$> intP)
        ,try $ between (string "[")  (string "]") (liftA2 Arrow (intP) (string "->" >> intP))
        ,try $ between (string "[")  (string "]") (string "oct" >> pure Oct)
        ,try $ between (string "[")  (string "]") (string "bksp" >> pure Bksp)
        ]
