module Parte4 where

import TLam (NTerm(..), subsTop)

-- Avaliacao call-by-value de termos nameless.
-- Referencia: Pierce, TAPL, Fig. 5-3 e secoes 6.2, 6.3 e 7.3.
-- Testes: ghc -e "testesParte4" Parte4.hs


-- Apenas abstracoes sao valores, segundo Pierce.
isValN :: NTerm -> Bool
isValN (NAbs _) = True
isValN _        = False

-- Just indica uma reducao; Nothing indica ausencia de regra.
evalNStep :: NTerm -> Maybe NTerm

-- E-AppAbs
evalNStep (NApp (NAbs t12) v2)
  | isValN v2 = Just (subsTop v2 t12)

-- E-App2
evalNStep (NApp v1 t2)
  | isValN v1 =
      case evalNStep t2 of
        Just t2' -> Just (NApp v1 t2')
        Nothing  -> Nothing

-- E-App1
evalNStep (NApp t1 t2) =
  case evalNStep t1 of
    Just t1' -> Just (NApp t1' t2)
    Nothing  -> Nothing

evalNStep _ = Nothing

-- Um passo de avaliacao
evalN :: NTerm -> NTerm
evalN t =
  case evalNStep t of
    Just t' -> t'
    Nothing -> t

-- Avalia ate que nenhuma regra seja aplicavel.
-- A igualdade entre termos nao garante o fim da avaliacao (ex: Omega).
evalNRec :: NTerm -> NTerm
evalNRec t =
  case evalNStep t of
    Just t' -> evalNRec t'
    Nothing -> t

-- ===========================================================
-- Testes individuais
-- ===========================================================

idN :: NTerm
idN = NAbs (NVar 0)

omega :: NTerm
omega = let d = NAbs (NApp (NVar 0) (NVar 0)) in NApp d d

check :: (Eq a, Show a) => String -> a -> a -> IO Bool
check nome obtido esperado = do
  let ok = obtido == esperado
  if ok
    then putStrLn ("[OK]    " ++ nome)
    else putStrLn ("[FALHA] " ++ nome ++ "\n  obtido: " ++ show obtido
                  ++ "\n  esperado: " ++ show esperado)
  return ok

testesParte4 :: IO ()
testesParte4 = do
  let ii = NApp idN idN
      corpo = NAbs (NApp idN (NVar 0))
      livre = NVar 3
      parado = NApp idN livre
  rs <- sequence
    [ check "isValN abstracao" (isValN idN) True
    , check "isValN variavel (criterio de Pierce)" (isValN livre) False
    , check "isValN aplicacao" (isValN ii) False
    , check "E-AppAbs: id id" (evalN ii) idN
    , check "E-App1: prioridade esquerda" (evalN (NApp ii ii)) (NApp idN ii)
    , check "E-App2: um passo no argumento" (evalN (NApp idN ii)) ii
    , check "evalNRec: varios passos" (evalNRec (NApp idN (NApp idN corpo))) corpo
    , check "Nao reduz sob lambda" (evalNStep (NAbs ii)) Nothing
    , check "Argumento livre bloqueia beta" (evalNRec parado) parado
    , check "Esquerda bloqueada impede avaliar argumento"
            (evalNStep (NApp livre ii)) Nothing
    , check "Sem captura: constante retorna variavel livre"
            (evalN (NApp (NAbs (NAbs (NVar 1))) (NAbs (NVar 4))))
            (NAbs (NAbs (NVar 5)))
    , check "Omega: ha reducao mesmo sem mudar o termo" (evalNStep omega) (Just omega)
    ]
  let aprovados = length (filter id rs)
  putStrLn ("\n" ++ show aprovados ++ "/" ++ show (length rs) ++ " testes passaram")
  if and rs then return () else fail "Ha testes com falha"
