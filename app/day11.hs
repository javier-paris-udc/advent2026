module Main(main) where

import AoC (applyInput, lexeme, symbol, intP)
import Text.Megaparsec (sepEndBy1, optional, choice, MonadParsec (try))
import Text.Megaparsec.Char (newline)


data Cond =
      Gt Int
    | Lt Int
    deriving (Show, Eq)

data Inst
    = Add Int (Maybe Cond)
    | Sub Int (Maybe Cond)
    deriving (Show, Eq)


main :: IO ()
main = applyInput (instP `sepEndBy1` newline) id (const '-')
  where
    instP = do
        inst <- choice
                   [try $ symbol "acc" >> symbol "=" >> symbol "acc" >> symbol "+" >> Add <$> lexeme intP
                   ,try $ symbol "acc" >> symbol "=" >> Sub <$> lexeme intP <* symbol "-" <* symbol "acc"
                   ]
        cond <- optional (symbol "if" >> symbol "acc" >> condP)
        return $ inst cond

    condP = choice [symbol "<" >> Lt <$> intP, symbol ">" >> Gt <$> intP]
