module Main(main) where

import AoC (applyInput, Parser, applyInputWith)
import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as Set
import Text.Megaparsec (many, sepEndBy1, choice)
import Text.Megaparsec.Char (newline, string)
import Data.List (sort)
import GHC.IO (unsafePerformIO)

data Tile = E | OB | UD | LR | LD | LU | RD | RU
    deriving (Eq, Ord)

data Dir = L | R | U | D
    deriving (Show, Eq, Ord)

instance Show Tile where
    show t = case t of
        E  -> "·"
        OB -> "█"
        UD -> "│"
        LR -> "─"
        LD -> "┐"
        LU -> "┘"
        RD -> "┌"
        RU -> "└"


type Board = Map.HashMap (Int, Int) Tile


complete :: Board -> Board
complete board
    | newBoard == board = board
    | otherwise = complete newBoard
  where
    newBoard = Map.mapWithKey check board

    check pos t =
        case t of
            E -> let connectable = filter (isConnectable pos) [L, R, U, D]
                     connected = filter (isConnected pos) [L, R, U, D]
                 in if length connected == 2
                        then toTile connected
                        else if length connected + length connectable == 2
                            then toTile (sort (connected ++ connectable))
                            else E
            v -> v

    isConnected (x, y) dir = case dir of
        U -> board Map.!? (x - 1, y) `elem` (Just <$> [UD, LD, RD])
        D -> board Map.!? (x + 1, y) `elem` (Just <$> [UD, LU, RU])
        L -> board Map.!? (x, y - 1) `elem` (Just <$> [LR, RD, RU])
        R -> board Map.!? (x, y + 1) `elem` (Just <$> [LR, LD, LU])

    isConnectable (x, y) dir = case dir of
        U -> board Map.!? (x - 1, y) == (Just E)
        D -> board Map.!? (x + 1, y) == (Just E)
        L -> board Map.!? (x, y - 1) == (Just E)
        R -> board Map.!? (x, y + 1) == (Just E)

    toTile l = case l of
        [U, D] -> UD
        [L, R] -> LR
        [L, U] -> LU
        [L, D] -> LD
        [R, U] -> RU
        [R, D] -> RD
        _      -> E


cost :: Board -> Int
cost = sum . Map.mapWithKey (\(x, y) t -> (1 + x + y * 1000) * tileCost t)
  where
    tileCost t = case t of
        E -> 0
        OB -> 0
        UD -> 2
        LR -> 3
        LD -> 7
        RD -> 5
        RU -> 11
        LU -> 13

show_board :: Board -> String
show_board b =
    let bList = Map.toList b
        maxX = maximum $ map (fst . fst) bList
        maxY = maximum $ map (snd . fst) bList
    in concatMap (\x -> concatMap (\y -> show (b Map.! (x, y))) [0 .. maxY] ++ "\n") [0 .. maxX]



solveP2 :: Board -> ()
solveP2 b = unsafePerformIO (putStrLn (show_board (complete b)))


solveP1 :: Board -> Int
solveP1 = cost . complete


boardP :: Parser Board
boardP = do
    rows <- many tileP `sepEndBy1` newline
    let board = [((x, y), v) | (x, r) <- zip [0..] rows, (y, v) <- zip [0..] r]
    return $ Map.fromList board
  where
    tileP = choice
        [string "." >> pure E
        ,string "#" >> pure OB
        ,string "|" >> pure UD
        ,string "-" >> pure LR
        ,string "F" >> pure RD
        ,string "7" >> pure LD
        ,string "L" >> pure RU
        ,string "J" >> pure LU
        ]


main :: IO ()
main = applyInput boardP solveP1 solveP2
