
-- PARTE 3: shifting e subsN  (De Bruijn)

-- Na integração, copie SÓ as funções shifting e subsN
-- (entre as marcas "COPIAR PARA TLam.hs") para o TLam.hs.

module Main where

import Control.Exception

-- copia local 
data NTerm = NVar Int
           | NAbs NTerm
           | NApp NTerm NTerm deriving (Show, Eq)

------ copiar para TLam.hs --------------------------------

-- shifting t c d = ↑d_c (t)   
-- Soma d aos índices livres de t. c é: quantos lambda já atravessamos.
--   k <  c -> variável ligada dentro do próprio termo: retorna k
--   k >= c -> variável livre: retorna k+  d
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

----------------- fim -----------------------------

-- Regra de beta já está no TLam.hs, usada aqui só p testar
subsTop :: NTerm -> NTerm -> NTerm
subsTop v2 t12 = shifting (subsN 0 (shifting v2 0 1) t12) 0 (-1)

-- ---------------------- testes ------------------------------
-- ---------------------- testes ------------------------------
check :: String -> NTerm -> NTerm -> IO Bool
check nome obtido esperado = do
  r <- try (evaluate (obtido == esperado)) :: IO (Either SomeException Bool)
  case r of
    Right True  -> putStrLn ("[OK]    " ++ nome) >> return True
    Right False -> putStrLn ("[FALHA] " ++ nome ++ "\n   obtido:   " ++ show obtido
                             ++ "\n   esperado: " ++ show esperado) >> return False
    Left _      -> putStrLn ("[ERRO]  " ++ nome) >> return False

idN :: NTerm
idN = NAbs (NVar 0)

-- Notacao dos testes:  \.t = NAbs t   |  numero = NVar   |  (a b) = NApp
--   shift d (t)    = shifting t 0 d
--   [j -> s] (t)   = subsN j s t
--   beta (f) a     = subsTop a (corpo de f)  (aplica a funcao f ao argumento a)

-- (nome do teste, termo) para o teste de ida e volta
amostras :: [(String, NTerm)]
amostras =
  [ ("0",                   NVar 0)
  , ("3",                   NVar 3)
  , ("\\.0",                idN)
  , ("\\.\\. 1 (0 2)",      NAbs (NAbs (NApp (NVar 1) (NApp (NVar 0) (NVar 2)))))
  , ("\\. 0 1 (\\. 0 1 2)", NAbs (NApp (NApp (NVar 0) (NVar 1)) (NAbs (NApp (NApp (NVar 0) (NVar 1)) (NVar 2)))))
  , ("4 (\\.5)",            NApp (NVar 4) (NAbs (NVar 5)))
  ]

main :: IO ()
main = do
  rs <- sequence
    [ -- shifting
      check "shift 2 (\\.\\. 1 (0 2)) = \\.\\. 1 (0 4)"
        (shifting (NAbs (NAbs (NApp (NVar 1) (NApp (NVar 0) (NVar 2))))) 0 2)
        (NAbs (NAbs (NApp (NVar 1) (NApp (NVar 0) (NVar 4)))))
    , check "shift 2 (\\. 0 1 (\\. 0 1 2)) = \\. 0 3 (\\. 0 1 4)"
        (shifting (NAbs (NApp (NApp (NVar 0) (NVar 1))
                              (NAbs (NApp (NApp (NVar 0) (NVar 1)) (NVar 2))))) 0 2)
        (NAbs (NApp (NApp (NVar 0) (NVar 3))
                    (NAbs (NApp (NApp (NVar 0) (NVar 1)) (NVar 4)))))
    , check "shift 2 (3) = 5"          (shifting (NVar 3) 0 2)    (NVar 5)
    , check "shift -1 (3) = 2"         (shifting (NVar 3) 0 (-1)) (NVar 2)
    , check "shift 5 com cutoff 2 (1) = 1" (shifting (NVar 1) 2 5) (NVar 1)
    , check "shift 7 (\\.0) = \\.0"    (shifting idN 0 7)         idN
    , check "shift 1 (\\.1) = \\.2"    (shifting (NAbs (NVar 1)) 0 1) (NAbs (NVar 2))
    , check "shift 1 (0 1) = 1 2"      (shifting (NApp (NVar 0) (NVar 1)) 0 1) (NApp (NVar 1) (NVar 2))

      -- subsN
    , check "[0 -> \\.0] (0) = \\.0"   (subsN 0 idN (NVar 0)) idN
    , check "[0 -> \\.0] (1) = 1"      (subsN 0 idN (NVar 1)) (NVar 1)
    , check "[0 -> 5] (\\.1) = \\.6"   (subsN 0 (NVar 5) (NAbs (NVar 1))) (NAbs (NVar 6))
    , check "[0 -> 5] (\\.0) = \\.0"   (subsN 0 (NVar 5) (NAbs (NVar 0))) (NAbs (NVar 0))
    , check "[1 -> 5] (\\. 2 0) = \\. 6 0"
        (subsN 1 (NVar 5) (NAbs (NApp (NVar 2) (NVar 0))))
        (NAbs (NApp (NVar 6) (NVar 0)))
    , check "[0 -> 2] (\\.\\.2) = \\.\\.4"
        (subsN 0 (NVar 2) (NAbs (NAbs (NVar 2)))) (NAbs (NAbs (NVar 4)))
    , check "[0 -> \\.0] (0 0) = (\\.0) (\\.0)"
        (subsN 0 idN (NApp (NVar 0) (NVar 0))) (NApp idN idN)

      -- beta completo (livro, secao 6.3)
    , check "beta (\\. 1 0 2) (\\.0) = 0 (\\.0) 1"
        (subsTop idN (NApp (NApp (NVar 1) (NVar 0)) (NVar 2)))
        (NApp (NApp (NVar 0) idN) (NVar 1))
    , check "beta (\\.0) 4 = 4"        (subsTop (NVar 4) (NVar 0)) (NVar 4)
    , check "beta (\\.\\.1) 4 = \\.5"  (subsTop (NVar 4) (NAbs (NVar 1))) (NAbs (NVar 5))
    ]
  -- shift 3 e depois shift -3 tem que devolver o mesmo termo
  ps <- sequence
    [ check ("shift 3 e depois shift -3 em (" ++ nome ++ ") = (" ++ nome ++ ")")
        (shifting (shifting t 0 3) 0 (-3)) t
    | (nome, t) <- amostras ]
  let tudo = rs ++ ps
  putStrLn ("\n" ++ show (length (filter id tudo)) ++ "/" ++ show (length tudo) ++ " testes passaram")
