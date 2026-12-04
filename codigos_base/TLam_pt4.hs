module TLam where

import Data.List

data Color = Red | Blue | Green deriving (Show,Eq)

data Term = Var Char
          | Abs Char Term 
          | App Term Term deriving (Show, Eq)


freeVars :: Term -> [Char]
freeVars (Var x) = [x]
freeVars (Abs x t1) = remove x (freeVars t1)
freeVars (App t1 t2) = (freeVars t1)++(freeVars t2)


remove :: Char -> [Char] -> [Char]
remove x [] = []
remove x (h:t) = if (x == h) then t else h:(remove x t)

-- Examples

ex_id = Abs 'x' (Var 'x') 

-- implementar a função de substituição

-- Todo modificar função de subs para nao capturar var e nem liberar
subs :: Char -> Term -> Term -> Term
subs x s (Var y) = if (x == y) then s else (Var y)
subs x s (Abs y t1) = Abs y (subs x s t1)
subs x s (App t1 t2) = App (subs x s t1) (subs x s t2)


-- Testa se é um valor
isVal :: Term -> Bool
isVal (Var y) = True
isVal (Abs x t1) = True
isVal _          = False


--Semantica: eval - função que avalia um passo de redução em um termo lambda
-- Semantica Operacional call-by-value
-- Todo: Verificar casos especiais (t2 já é um valor)
eval :: Term -> Term
eval (Var x)     = (Var x)
eval (Abs x t1)  = (Abs x t1)
eval (App (Abs x t12) t2) = if (isVal t2) then (subs x t2) t12
                            else let t2' = eval t2
                                 in (App (Abs x t12) t2')
eval (App t1 t2) = if (isVal t1) then let t2' = eval t2
                                      in (App t1 t2')
                   else let t1' = eval t1
                        in (App t1' t2)     

id1 = Abs 'x' (Var 'x')
exemplo1= (App id1 (App id1 (Abs 'z' (App id1 (Var 'z')))))

tru = Abs 't' (Abs 'f' (Var 't'))
fls = Abs 't' (Abs 'f' (Var 'f'))



--add1 :: (Int, Int) -> Int
--add1 (x,y) = x+y

--add2 :: Int -> Int -> Int
--add2 x y = x + y

-- Representação Nameless 

data NTerm = NVar Int
          | NAbs  NTerm 
          | NApp NTerm NTerm deriving (Show, Eq)

-- Contexto de nomes: lista de duplas ou mapeamento
type Gamma = [(Char,Int)]

gamma1 = [('b',0),('a',1),('z',2),('y',3),('x',4)]

-- ToDo
removeNames :: Gamma -> Term -> NTerm
removeNames  g (Var x) = NVar (findfirst x g)
--removeNames

-- ToDo 
findfirst :: Char -> Gamma -> Int
findfirst = undefined

-- ToDo
restoreNames :: Gamma -> NTerm -> Term
restoreNames g (NVar n) = Var (findName n g)

--ToDo
findName :: Int -> Gamma -> Char
findName = undefined


-- Shifting: incremento de var livres
--ToDo
shifting :: NTerm -> Int -> Int -> NTerm
shifting (NVar k) c d = if k < c then (NVar k) 
                        else (NVar (k+d))
--shifting = ...      


-- Substituição em termos Nameless
-- ToDo
subsN :: Int -> NTerm -> NTerm -> NTerm
subsN j s (NVar k) = if j==k then s
                     else (NVar k)
--subsN j s (NAbs t1) = ...

isValN :: NTerm -> Bool
isValN = undefined

--Eval em termos Nameless: call-by-value
evalN :: NTerm -> NTerm
evalN (NApp (NAbs t12) t2) = if (isValN t2) 
                             then (shifting (subsN 0 (shifting t2 0 1) t12) 0 (-1))
                             else t2                    
























