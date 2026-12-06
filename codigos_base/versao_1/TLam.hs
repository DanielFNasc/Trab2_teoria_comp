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
-- Como 'bind' coloca o nome mais interno na frente, a primeira ocorrência
-- na lista é sempre a ligação mais próxima.
findfirst :: Char -> Gamma -> Int
findfirst x g = case lookup x g of
  Just i  -> i
  Nothing -> error ("Variavel livre sem indice no contexto: " ++ [x])

-- Nome associado ao índice n
findName :: Int -> Gamma -> Char
findName n g = case [c | (c, i) <- g, i == n] of
  (c:_) -> c
  []    -> error ("Indice sem nome no contexto: " ++ show n)

-- Nome novo que não aparece em Gamma (primeira letra livre de a..z, depois A..Z)
freshName :: Gamma -> Char
freshName g = case [c | c <- ['a'..'z'] ++ ['A'..'Z'], c `notElem` map fst g] of
  (c:_) -> c
  []    -> error "Sem nomes novos disponiveis"

-- Versão auxiliar COM contexto (precisa dele para entrar nas abstrações)
removeNamesG :: Gamma -> Term -> NTerm
removeNamesG g (Var x)     = NVar (findfirst x g)
removeNamesG g (Abs x t)   = NAbs (removeNamesG (bind x g) t)
removeNamesG g (App t1 t2) = NApp (removeNamesG g t1) (removeNamesG g t2)

restoreNamesG :: Gamma -> NTerm -> Term
restoreNamesG g (NVar n)     = Var (findName n g)
restoreNamesG g (NAbs t)     = let x = freshName g
                               in Abs x (restoreNamesG (bind x g) t)
restoreNamesG g (NApp t1 t2) = App (restoreNamesG g t1) (restoreNamesG g t2)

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

-- Criterio de Pierce (Fig. 5-3): somente abstracoes sao valores.
-- Tratamento de variaveis como valores pendente de confirmacao do grupo.
isValN :: NTerm -> Bool
isValN (NAbs _) = True
isValN _        = False
-- UM passo de avaliação (livro, Fig. 5-3)
-- Executa um passo, indicando se alguma regra foi aplicada
evalNStep :: NTerm -> Maybe NTerm

-- E-AppAbs: reducao beta
evalNStep (NApp (NAbs t12) v2)
  | isValN v2 = Just (subsTop v2 t12)

-- E-App2: avalia o argumento
evalNStep (NApp v1 t2)
  | isValN v1 =
      case evalNStep t2 of
        Just t2' -> Just (NApp v1 t2')
        Nothing  -> Nothing

-- E-App1: avalia o lado esquerdo
evalNStep (NApp t1 t2) =
  case evalNStep t1 of
    Just t1' -> Just (NApp t1' t2)
    Nothing  -> Nothing

-- Nenhuma regra aplicavel
evalNStep _ = Nothing

-- Interface publica: um passo de avaliacao
evalN :: NTerm -> NTerm
evalN t =
  case evalNStep t of
    Just t' -> t'
    Nothing -> t

-- Repete a avaliacao ate que nenhuma regra seja aplicavel
evalNRec :: NTerm -> NTerm
evalNRec t =
  case evalNStep t of
    Just t' -> evalNRec t'
    Nothing -> t
