{
-- ===========================================================
-- PESSOA 1: lexer + gramática Happy.
-- Gera Parser.hs com:  happy Parser.y
-- Este modulo DEFINE o tipo Term (TLam.hs apenas importa).
-- Parser NAO pode importar TLam (evita dependência circular).
-- ===========================================================
module Parser where

import Data.Char
}

%name parserLam
%tokentype { Token }
%error { parseError }

%token
  lam { TLambda }
  var { TVar $$ }
  '.' { TDot }
  '(' { TOpen }
  ')' { TClose }

%%

-- O corpo da abstração vai o mais à direita possível
Exp : lam var '.' Exp   { Abs $2 $4 }
    | App               { $1 }

-- Aplicação associa à esquerda: s t u = (s t) u
App : App Atom          { App $1 $2 }
    | Atom              { $1 }

Atom : var              { Var $1 }
     | '(' Exp ')'      { $2 }

{
parseError :: [Token] -> a
parseError _ = error "Erro de sintaxe"

data Token = TLambda | TVar Char | TDot | TOpen | TClose
  deriving (Show, Eq)

-- Sintaxe abstrata com nomes (única definição de Term do projeto)
data Term = Var Char
          | Abs Char Term
          | App Term Term deriving (Show, Eq)

-- TODO (Pessoa 1): revisar/testar. Aceita '\' ou 'λ' como lambda.
-- Variáveis têm UMA letra (Term usa Char).
lexer :: String -> [Token]
lexer [] = []
lexer (c:cs)
  | isSpace c            = lexer cs
  | c == '\\' || c == 'λ' = TLambda : lexer cs
  | c == '.'             = TDot   : lexer cs
  | c == '('             = TOpen  : lexer cs
  | c == ')'             = TClose : lexer cs
  | isAlpha c            = TVar c : lexer cs
  | otherwise            = error ("Caractere invalido: " ++ [c])
}
