module Main where

import Parser (Term, lexer, parserLam)
import TLam

-- Cada saída encaixa na entrada da próxima (composição com o ponto):
-- String -> [Token] -> Term -> NTerm -> NTerm -> Term
pipeline :: String -> Term
pipeline = restoreNames . evalNRec . removeNames . parserLam . lexer

main :: IO ()
main = getContents >>= print . pipeline
