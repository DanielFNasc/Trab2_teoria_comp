{
module ParserToDo where
import Data.Char
}

%name parserlamb
%tokentype { Token }
%error { parseError }

%token
	lam { TokenLam } 
	var { TokenVar $$ }
	'.' { TokenPoint }
	'(' { TokenOB }
	')' { TokenCB }
	
%%

-- regras de producao da gramatica

CalcLamb : lam var '.' CalcLamb               { Abs $2 ( $4 ) }
         | lam var '.' '('CalcLamb')'         { Abs $2 ( $5 ) }
-- Continuar	     ...
{

parseError :: [Token] -> a
parseError b = error "Parse Error"

data Term 
		= Abs Char Term
		| App Term Term
		| Var Char
	deriving Show

data Token 
		= TokenVar Char
		| TokenPoint
		| TokenOB
		| TokenCB
		| TokenLam 
	deriving Show

- ToDo: implementar a função lexer abaixo
lexer :: String -> [Token]
lexer [] = []
lexer (c:cs) = undefined


main = getContents >>= print . parserlamb .lexer

}
