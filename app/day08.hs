module Main(main) where

import AoC                  (applyInput, intP, lexeme, symbol)
import Text.Megaparsec      (many)
import Text.Megaparsec.Char (alphaNumChar, newline)


extension :: Int -> (Int, Int)
extension pos = aux 0
  where
    aux i =
        let startI = i * (i + 1) `div` 2
        in if startI + i + 1 > pos
            then (i + 1, pos - startI)
            else aux (i + 1)


genPassChar :: String -> Int -> Char
genPassChar seed pos = aux pos (extension (pos - seedLen))
  where
    seedLen = length seed

    aux i (ext, extPos)
        | i < seedLen = seed !! i
        | otherwise = aux (ext + (ext - extPos) - 2) (extension (ext + (ext - extPos) -2 - seedLen))


extend :: String -> String
extend pass = pass ++ aux 1 pass
  where
    aux n pwd =
        let newSegment = reverse $ take n $ drop (n - 1) pwd
            newPass = pwd ++ newSegment
        in newSegment ++ aux (n + 1) newPass


solveP2 :: (String, Int, Int) -> String
solveP2 (seed, start, len) = map (genPassChar seed) [realStart - 1 .. realStart + len - 2]
  where
    realStart = start + 100_000_000_000_000


solveP1 :: (String, Int, Int) -> String
solveP1 (seed, start, len) = take len $ drop (start - 1) $ extend seed


main :: IO ()
main = applyInput passP solveP1 solveP2
  where
    passP = do
        seed  <- symbol "Seed:" >> lexeme (many alphaNumChar) <* newline
        start <- symbol "Password start:" >> lexeme intP <* newline
        len   <- symbol "Password length:" >> lexeme intP
        return (seed, start, len)