-- Rodar:  happy Parser.y && runghc Tests.hs
module Main where

import Control.Exception
import Parser
import TLam

check :: (Eq a, Show a) => String -> a -> a -> IO Bool
check nome obtido esperado = do
  r <- try (evaluate (obtido == esperado)) :: IO (Either SomeException Bool)
  case r of
    Right True  -> putStrLn ("[OK]    " ++ nome) >> return True
    Right False -> putStrLn ("[FALHA] " ++ nome ++ "\n   obtido:   " ++ show obtido
                             ++ "\n   esperado: " ++ show esperado) >> return False
    Left _      -> putStrLn ("[ERRO]  " ++ nome ++ " (nao implementado?)") >> return False

-- texto -> parser -> removeNames -> avaliacao completa (compara sem nomes)
run :: String -> NTerm
run = evalNRec . removeNames . parserLam . lexer

idN :: NTerm
idN = NAbs (NVar 0)

main :: IO ()
main = do
  rs <- sequence
    [ -- PESSOA 1: parser/lexer
      check "P1 lexer" (lexer "\\x.x") [TLambda, TVar 'x', TDot, TVar 'x']
    , check "P1 aplicacao esquerda" (parserLam (lexer "x y z"))
            (App (App (Var 'x') (Var 'y')) (Var 'z'))
    , check "P1 corpo vai ate a direita" (parserLam (lexer "\\x.\\y.x y"))
            (Abs 'x' (Abs 'y' (App (Var 'x') (Var 'y'))))
    , check "P1 parenteses" (parserLam (lexer "(\\x.x) (\\y.y)"))
            (App (Abs 'x' (Var 'x')) (Abs 'y' (Var 'y')))

      -- PESSOA 2: nomes
    , check "P2 findfirst" (findfirst 'x' gamma1) 4
    , check "P2 findName" (findName 1 gamma1) 'a'
    , check "P2 sombreamento" (findfirst 'x' (bind 'x' gamma1)) 0
    , check "P2 \\x.x" (removeNames (Abs 'x' (Var 'x'))) idN
    , check "P2 \\x.\\y.x (y x)"
            (removeNames (Abs 'x' (Abs 'y' (App (Var 'x') (App (Var 'y') (Var 'x'))))))
            (NAbs (NAbs (NApp (NVar 1) (NApp (NVar 0) (NVar 1)))))
    , check "P2 livres x (y z)"
            (removeNames (App (Var 'x') (App (Var 'y') (Var 'z'))))
            (NApp (NVar 4) (NApp (NVar 3) (NVar 2)))
    , check "P2 \\w.y w" (removeNames (Abs 'w' (App (Var 'y') (Var 'w'))))
            (NAbs (NApp (NVar 4) (NVar 0)))
    , check "P2 \\w.\\a.x" (removeNames (Abs 'w' (Abs 'a' (Var 'x'))))
            (NAbs (NAbs (NVar 6)))
    , check "P2 ida e volta"
            (let n = NAbs (NAbs (NApp (NVar 1) (NVar 0))) in removeNames (restoreNames n))
            (NAbs (NAbs (NApp (NVar 1) (NVar 0))))

      -- PESSOA 3: shifting e substituicao (exercicio 6.2.2 do livro)
    , check "P3 shift 2 (\\.\\. 1 (0 2))"
            (shifting (NAbs (NAbs (NApp (NVar 1) (NApp (NVar 0) (NVar 2))))) 0 2)
            (NAbs (NAbs (NApp (NVar 1) (NApp (NVar 0) (NVar 4)))))
    , check "P3 shift 2 (\\. 0 1 (\\. 0 1 2))"
            (shifting (NAbs (NApp (NApp (NVar 0) (NVar 1))
                                  (NAbs (NApp (NApp (NVar 0) (NVar 1)) (NVar 2))))) 0 2)
            (NAbs (NApp (NApp (NVar 0) (NVar 3))
                        (NAbs (NApp (NApp (NVar 0) (NVar 1)) (NVar 4)))))
    , check "P3 shift negativo" (shifting (NVar 3) 0 (-1)) (NVar 2)
    , check "P3 subsN var igual" (subsN 0 idN (NVar 0)) idN
    , check "P3 subsN var diferente" (subsN 0 idN (NVar 1)) (NVar 1)
    , check "P3 subsN sob lambda" (subsN 0 (NVar 5) (NAbs (NVar 1))) (NAbs (NVar 6))
    , check "P3 subsN aplicacao" (subsN 0 idN (NApp (NVar 0) (NVar 0))) (NApp idN idN)

      -- PESSOA 4: avaliacao
    , check "P4 isValN abs" (isValN idN) True
    , check "P4 isValN app" (isValN (NApp idN idN)) False
    , check "P4 um passo id id" (evalN (NApp idN idN)) idN
    , check "P4 passo no argumento"
            (evalN (NApp idN (NApp idN idN))) (NApp idN idN)
    , check "P4 evalNRec id (id (\\z. id z))"
            (evalNRec (NApp idN (NApp idN (NAbs (NApp idN (NVar 0))))))
            (NAbs (NApp idN (NVar 0)))

      -- INTEGRACAO (ponta a ponta)
    , check "E2E id id" (run "(\\x.x) (\\y.y)") idN
    , check "E2E tru v w" (run "(\\t.\\f.t) (\\x.x) (\\y.\\z.z)") idN
    , check "E2E and tru fls"
            (run "(\\b.\\c.b c (\\t.\\f.f)) (\\t.\\f.t) (\\t.\\f.f)")
            (NAbs (NAbs (NVar 0)))
    , check "E2E aninhado" (run "(\\x.x) ((\\x.x) (\\z.(\\x.x) z))")
            (NAbs (NApp idN (NVar 0)))
    , check "E2E sombreamento (ex. foo)" (run "(\\x.\\x.x) (\\x.x)") idN
    , check "E2E funcao constante" (run "(\\x.\\y.x) (\\z.z)") (NAbs idN)
    , check "E2E livre fica parado" (run "x y") (NApp (NVar 4) (NVar 3))
    , check "E2E scc c1 nao reduz sob lambda"
            (run "(\\n.\\s.\\z.s (n s z)) (\\s.\\z.s z)")
            (NAbs (NAbs (NApp (NVar 1)
              (NApp (NApp (NAbs (NAbs (NApp (NVar 1) (NVar 0)))) (NVar 1)) (NVar 0)))))
    ]
  putStrLn ("\n" ++ show (length (filter id rs)) ++ "/" ++ show (length rs) ++ " testes passaram")
