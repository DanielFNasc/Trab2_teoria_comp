module TLam where

import Data.List
import Parser (Term(..))   -- Term vem do Parser. NÃO redefinir aqui.

-- ===========================================================
-- Representação nameless (de Bruijn)
-- ===========================================================
data NTerm = NVar Int
           | NAbs NTerm
           | NApp NTerm NTerm deriving (Show, Eq)

-- Contexto de nomes GLOBAL (a professora pediu: sem passar Gamma como parâmetro
-- nas funções que o main compõe)
type Gamma = [(Char,Int)]

gamma1 :: Gamma
gamma1 = [('b',0),('a',1),('z',2),('y',3),('x',4)]

-- Auxiliares prontos (usados pela Pessoa 2) -------------------
freeVars :: Term -> [Char]
freeVars (Var x)     = [x]
freeVars (Abs x t1)  = remove x (freeVars t1)
freeVars (App t1 t2) = freeVars t1 ++ freeVars t2

remove :: Char -> [Char] -> [Char]
remove _ [] = []
remove x (h:t) = if x == h then t else h : remove x t

-- Ao entrar num λ: todos os índices sobem 1 e o novo nome ganha índice 0
bind :: Char -> Gamma -> Gamma
bind x g = (x,0) : map (\(c,i) -> (c,i+1)) g

-- ===========================================================
-- PESSOA 2: conversão Term <-> NTerm
-- ===========================================================

-- Índice da PRIMEIRA ocorrência do nome (respeita sombreamento)
findfirst :: Char -> Gamma -> Int
findfirst = undefined

-- Nome associado ao índice n
findName :: Int -> Gamma -> Char
findName = undefined

-- Nome novo que não aparece em Gamma (ex.: primeira letra de ['a'..'z'] livre)
freshName :: Gamma -> Char
freshName = undefined

-- Versão auxiliar COM contexto (precisa dele para entrar nas abstrações)
removeNamesG :: Gamma -> Term -> NTerm
removeNamesG = undefined
-- dicas: Var x -> NVar (findfirst x g)
--        Abs x t -> NAbs (removeNamesG (bind x g) t)
--        App a b -> NApp (removeNamesG g a) (removeNamesG g b)

restoreNamesG :: Gamma -> NTerm -> Term
restoreNamesG = undefined
-- dicas: NVar n -> Var (findName n g)
--        NAbs t -> let x = freshName g in Abs x (restoreNamesG (bind x g) t)
--        NApp a b -> App (restoreNamesG g a) (restoreNamesG g b)

-- Versões finais, SEM Gamma na assinatura (usadas no main)
removeNames :: Term -> NTerm
removeNames = removeNamesG gamma1

restoreNames :: NTerm -> Term
restoreNames = restoreNamesG gamma1

-- ===========================================================
--  shifting e substituição em termos nameless: ok 
-- já integrado 
-- ===========================================================

-- shifting t c d: soma d aos índices >= c (c = cutoff)
shifting :: NTerm -> Int -> Int -> NTerm
shifting (NVar k) c d
  | k < c     = NVar k
  | otherwise = NVar (k + d)
shifting (NAbs t1) c d    = NAbs (shifting t1 (c + 1) d)   -- entrou num lambda: c+1
shifting (NApp t1 t2) c d = NApp (shifting t1 c d) (shifting t2 c d)

-- subsN j s t = [j -> s] t   
-- troca a variável de índice j por s dentro de t
subsN :: Int -> NTerm -> NTerm -> NTerm
subsN j s (NVar k)
  | k == j    = s
  | otherwise = NVar k
subsN j s (NAbs t1)    = NAbs (subsN (j + 1) (shifting s 0 1) t1)
  -- sob um lambda, o índice alvo vira j+1 e s sobe 1 (o contexto ficou maior)
subsN j s (NApp t1 t2) = NApp (subsN j s t1) (subsN j s t2)

-- ===========================================================
-- PESSOA 4: avaliação call-by-value em termos nameless
-- ===========================================================

-- Pronto: regra de beta  (λ.t12) v2 -> ↑-1( [0 -> ↑1(v2)] t12 )
subsTop :: NTerm -> NTerm -> NTerm
subsTop v2 t12 = shifting (subsN 0 (shifting v2 0 1) t12) 0 (-1)

-- DECISÃO DO GRUPO: NVar conta como valor? (o livro: só abstrações;
-- o isVal com nomes da professora: Var também). Combinem e documentem.
isValN :: NTerm -> Bool
isValN = undefined

-- UM passo de avaliação (livro, Fig. 5-3)
evalN :: NTerm -> NTerm
evalN = undefined
-- dicas (nesta ordem):
--   NApp (NAbs t12) v2 | isValN v2 -> subsTop v2 t12      -- E-AppAbs
--   NApp v1 t2 | isValN v1         -> NApp v1 (evalN t2)  -- E-App2
--   NApp t1 t2                     -> NApp (evalN t1) t2  -- E-App1
--   t                              -> t                   -- sem regra

-- Repete evalN até a forma normal (para quando um passo não muda o termo)
evalNRec :: NTerm -> NTerm
evalNRec = undefined
