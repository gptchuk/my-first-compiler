module ASTPrint ( renderPrograma, imprimirPrograma ) where

import AST

data Arvore = Arvore String [Arvore]

renderPrograma :: Programa -> String
renderPrograma = desenha . programaArvore

imprimirPrograma :: Programa -> IO ()
imprimirPrograma = putStr . renderPrograma

programaArvore :: Programa -> Arvore
programaArvore (Prog funcoes definicoes variaveis comandos) =
    Arvore "Prog"
        [ Arvore "Funcao" (map funcaoArvore funcoes)
        , Arvore "Definicoes" (map definicaoArvore definicoes)
        , Arvore "Var" (map variavelArvore variaveis)
        , blocoArvore "Bloco principal" comandos
        ]

funcaoArvore :: Funcao -> Arvore
funcaoArvore (nome :->: (parametros, retorno)) =
    Arvore (":->: " ++ nome ++ " :: " ++ show retorno)
        [Arvore "Parametros" (map variavelArvore parametros)]

definicaoArvore :: (Id, [Var], Bloco) -> Arvore
definicaoArvore (nome, variaveis, comandos) =
    Arvore ("Definicao " ++ nome)
        [ Arvore "Var" (map variavelArvore variaveis)
        , blocoArvore "Bloco" comandos
        ]

variavelArvore :: Var -> Arvore
variavelArvore (nome :#: (tipo, indice)) =
    Arvore (" :#: " ++ nome ++ " :: (" ++ show tipo ++ ", " ++ show indice ++ ")") []

blocoArvore :: String -> Bloco -> Arvore
blocoArvore nome comandos = Arvore nome (map comandoArvore comandos)

comandoArvore :: Comando -> Arvore
comandoArvore (If condicao entao senao) =
    Arvore "If" [logicaArvore condicao, blocoArvore "Then" entao, blocoArvore "Else" senao]
comandoArvore (While condicao corpo) =
    Arvore "While" [logicaArvore condicao, blocoArvore "Bloco" corpo]
comandoArvore (Atrib nome expressao) = Arvore ("Atrib " ++ nome) [exprArvore expressao]
comandoArvore (Leitura nome) = Arvore ("Leitura " ++ nome) []
comandoArvore (Imp expressao) = Arvore "Imp" [exprArvore expressao]
comandoArvore (Ret Nothing) = Arvore "Ret Nothing" []
comandoArvore (Ret (Just expressao)) = Arvore "Ret (Just)" [exprArvore expressao]
comandoArvore (Proc nome argumentos) =
    Arvore ("Proc " ++ nome) (map exprArvore argumentos)

exprArvore :: Expr -> Arvore
exprArvore (Add a b) = binaria "Add" a b
exprArvore (Sub a b) = binaria "Sub" a b
exprArvore (Mul a b) = binaria "Mul" a b
exprArvore (Div a b) = binaria "Div" a b
exprArvore (Neg a) = Arvore "Neg" [exprArvore a]
exprArvore (Const (CDouble n)) = Arvore "Const" [Arvore ("CDouble " ++ show n) []]
exprArvore (Const (CInt n)) = Arvore "Const" [Arvore ("CInt " ++ show n) []]
exprArvore (IdVar nome) = Arvore ("IdVar " ++ nome) []
exprArvore (Chamada nome argumentos) =
    Arvore ("Chamada " ++ nome) (map exprArvore argumentos)
exprArvore (Lit texto) = Arvore ("Lit " ++ show texto) []
exprArvore (IntDouble a) = Arvore "IntDouble" [exprArvore a]
exprArvore (DoubleInt a) = Arvore "DoubleInt" [exprArvore a]

binaria :: String -> Expr -> Expr -> Arvore
binaria operador a b = Arvore operador [exprArvore a, exprArvore b]

logicaArvore :: ExprL -> Arvore
logicaArvore (And a b) = Arvore "And" [logicaArvore a, logicaArvore b]
logicaArvore (Or a b) = Arvore "Or" [logicaArvore a, logicaArvore b]
logicaArvore (Not a) = Arvore "Not" [logicaArvore a]
logicaArvore (Rel a) = Arvore "Rel" [relacionalArvore a]

relacionalArvore :: ExprR -> Arvore
relacionalArvore (Req a b) = relacional "Req" a b
relacionalArvore (Rdif a b) = relacional "Rdif" a b
relacionalArvore (Rlt a b) = relacional "Rlt" a b
relacionalArvore (Rgt a b) = relacional "Rgt" a b
relacionalArvore (Rle a b) = relacional "Rle" a b
relacionalArvore (Rge a b) = relacional "Rge" a b

relacional :: String -> Expr -> Expr -> Arvore
relacional operador a b = Arvore operador [exprArvore a, exprArvore b]

desenha :: Arvore -> String
desenha (Arvore nome filhos) = unlines (nome : desenhaFilhos "" filhos)

desenhaFilhos :: String -> [Arvore] -> [String]
desenhaFilhos _ [] = []
desenhaFilhos prefixo filhos = concatMap desenhaFilho (zip [0..] filhos)
  where
    total = length filhos
    desenhaFilho (indice, Arvore nome netos) =
        let ultimo = indice == total - 1
            ramo = if ultimo then "└── " else "├── "
            proximoPrefixo = prefixo ++ if ultimo then "    " else "│   "
        in (prefixo ++ ramo ++ nome) : desenhaFilhos proximoPrefixo netos
