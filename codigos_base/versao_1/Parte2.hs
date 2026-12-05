-- PARTE 2: conversão Term <-> NTerm (removeNames / restoreNames)
--
-- Teste individual:   runghc Parte2.hs
--
-- Na integração, copie SÓ o trecho entre as marcas "COPIAR PARA TLam.hs"
-- (findfirst, findName, freshName, removeNamesG, restoreNamesG).
-- Tudo fora das marcas é cópia local só para este arquivo rodar sozinho.

module Main where

import Control.Exception

-- ---------- cópias locais (já existem no Parser.y / TLam.hs) ----------

data Term = Var Char
          | Abs Char Term
          | App Term Term deriving (Show, Eq)

data NTerm = NVar Int
           | NAbs NTerm
           | NApp NTerm NTerm deriving (Show, Eq)

type Gamma = [(Char,Int)]

gamma1 :: Gamma
gamma1 = [('b',0),('a',1),('z',2),('y',3),('x',4)]

bind :: Char -> Gamma -> Gamma
bind x g = (x,0) : map (\(c,i) -> (c,i+1)) g

removeNames :: Term -> NTerm
removeNames = removeNamesG gamma1

restoreNames :: NTerm -> Term
restoreNames = restoreNamesG gamma1

------ COPIAR PARA TLam.hs --------------------------------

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

----------------- fim -----------------------------------

-- ---------------------- testes ------------------------------

check :: (Eq a, Show a) => String -> a -> a -> IO Bool
check nome obtido esperado = do
  r <- try (evaluate (obtido == esperado)) :: IO (Either SomeException Bool)
  case r of
    Right True  -> putStrLn ("[OK]    " ++ nome) >> return True
    Right False -> putStrLn ("[FALHA] " ++ nome ++ "\n   obtido:   " ++ show obtido
                             ++ "\n   esperado: " ++ show esperado) >> return False
    Left _      -> putStrLn ("[ERRO]  " ++ nome ++ " (nao implementado?)") >> return False

-- passa se avaliar o valor LANÇA exceção (erro esperado)
checkErro :: Show a => String -> a -> IO Bool
checkErro nome valor = do
  r <- try (evaluate (length (show valor))) :: IO (Either SomeException Int)
  case r of
    Left _  -> putStrLn ("[OK]    " ++ nome ++ " (erro esperado)") >> return True
    Right _ -> putStrLn ("[FALHA] " ++ nome ++ " deveria dar erro") >> return False

idN :: NTerm
idN = NAbs (NVar 0)

-- termos com nomes para o teste de ida e volta (Term -> NTerm -> Term -> NTerm)
amostras :: [(String, Term)]
amostras =
  [ ("x",                 Var 'x')
  , ("\\x.x",             Abs 'x' (Var 'x'))
  , ("\\x.\\y.x (y x)",   Abs 'x' (Abs 'y' (App (Var 'x') (App (Var 'y') (Var 'x')))))
  , ("\\x.\\x.x",         Abs 'x' (Abs 'x' (Var 'x')))
  , ("(\\x.x) (\\y.y)",   App (Abs 'x' (Var 'x')) (Abs 'y' (Var 'y')))
  , ("\\w.y w",           Abs 'w' (App (Var 'y') (Var 'w')))
  , ("\\t.\\f.t",         Abs 't' (Abs 'f' (Var 't')))
  ]

main :: IO ()
main = do
  rs <- sequence
    [ -- findfirst / findName
      check "findfirst x gamma1 = 4"  (findfirst 'x' gamma1) 4
    , check "findfirst b gamma1 = 0"  (findfirst 'b' gamma1) 0
    , check "findfirst a gamma1 = 1"  (findfirst 'a' gamma1) 1
    , check "findName 1 gamma1 = a"   (findName 1 gamma1) 'a'
    , check "findName 0 gamma1 = b"   (findName 0 gamma1) 'b'
    , check "findName 4 gamma1 = x"   (findName 4 gamma1) 'x'
    , check "sombreamento: findfirst x (bind x gamma1) = 0"
        (findfirst 'x' (bind 'x' gamma1)) 0
    , check "apos bind, x antigo some e y sobe: findfirst y = 4"
        (findfirst 'y' (bind 'x' gamma1)) 4
    , checkErro "findfirst de nome fora do contexto" (findfirst 'q' gamma1)
    , checkErro "findName de indice fora do contexto" (findName 9 gamma1)

      -- freshName
    , check "freshName [] = a"            (freshName []) 'a'
    , check "freshName gamma1 = c"        (freshName gamma1) 'c'
    , check "freshName (bind c gamma1) = d" (freshName (bind 'c' gamma1)) 'd'

      -- removeNames
    , check "removeNames \\x.x" (removeNames (Abs 'x' (Var 'x'))) idN
    , check "removeNames \\x.\\y.x (y x)"
        (removeNames (Abs 'x' (Abs 'y' (App (Var 'x') (App (Var 'y') (Var 'x'))))))
        (NAbs (NAbs (NApp (NVar 1) (NApp (NVar 0) (NVar 1)))))
    , check "removeNames livres x (y z)"
        (removeNames (App (Var 'x') (App (Var 'y') (Var 'z'))))
        (NApp (NVar 4) (NApp (NVar 3) (NVar 2)))
    , check "removeNames \\w.y w"
        (removeNames (Abs 'w' (App (Var 'y') (Var 'w'))))
        (NAbs (NApp (NVar 4) (NVar 0)))
    , check "removeNames \\w.\\a.x"
        (removeNames (Abs 'w' (Abs 'a' (Var 'x'))))
        (NAbs (NAbs (NVar 6)))
    , check "removeNames sombreamento \\x.\\x.x"
        (removeNames (Abs 'x' (Abs 'x' (Var 'x'))))
        (NAbs (NAbs (NVar 0)))
    , check "removeNames \\a.a (usa a como ligada, nao a livre)"
        (removeNames (Abs 'a' (Var 'a'))) idN
    , checkErro "removeNames de livre desconhecida (q)" (removeNames (Var 'q'))

      -- restoreNames
    , check "restoreNames \\.0 = \\c.c"
        (restoreNames idN) (Abs 'c' (Var 'c'))
    , check "restoreNames \\.1 = \\c.b"
        (restoreNames (NAbs (NVar 1))) (Abs 'c' (Var 'b'))
    , check "restoreNames livre 4 = x" (restoreNames (NVar 4)) (Var 'x')
    , check "restoreNames 4 (\\.5) = x (\\c.x)"
        (restoreNames (NApp (NVar 4) (NAbs (NVar 5))))
        (App (Var 'x') (Abs 'c' (Var 'x')))
    , check "restoreNames \\.\\. 1 0 = \\c.\\d.c d"
        (restoreNames (NAbs (NAbs (NApp (NVar 1) (NVar 0)))))
        (Abs 'c' (Abs 'd' (App (Var 'c') (Var 'd'))))
    , check "restoreNames 22 lambdas aninhados nao estoura nomes"
        (length (show (restoreNames (iterate NAbs (NVar 0) !! 22))) > 0) True
    , checkErro "restoreNames de indice livre sem nome" (restoreNames (NVar 9))

      -- ida e volta
    , check "P2 ida e volta (do enunciado de Tests.hs)"
        (let n = NAbs (NAbs (NApp (NVar 1) (NVar 0))) in removeNames (restoreNames n))
        (NAbs (NAbs (NApp (NVar 1) (NVar 0))))
    ]
  -- Term -> NTerm -> Term -> NTerm tem que dar o mesmo NTerm
  -- (os nomes podem mudar, os indices nao: equivalencia alfa)
  ps <- sequence
    [ check ("ida e volta em (" ++ nome ++ ")")
        (removeNames (restoreNames (removeNames t))) (removeNames t)
    | (nome, t) <- amostras ]
  let tudo = rs ++ ps
  putStrLn ("\n" ++ show (length (filter id tudo)) ++ "/" ++ show (length tudo) ++ " testes passaram")
