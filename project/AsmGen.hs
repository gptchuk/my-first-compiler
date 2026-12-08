module AsmGen (gerar) where

import AST
import Semantic (TabelaLocal, TabelaGlobal)
import Control.Monad.State

novoLabel :: State Int String
novoLabel = do
  n <- get
  put (n + 1)
  return ("l" ++ show n)

tipoVariavel :: Var -> Tipo
tipoVariavel (_ :#: (tipo, _)) = tipo

nomeVariavel :: Var -> Id
nomeVariavel (nome :#: _) = nome

indiceVariavel :: Var -> Int
indiceVariavel (_ :#: (_, indice)) = indice

nomeFuncao :: Funcao -> Id
nomeFuncao (nome :->: (_, _)) = nome

parametrosFuncao :: Funcao -> [Var]
parametrosFuncao (_ :->: (params, _)) = params

retornoFuncao :: Funcao -> Tipo
retornoFuncao (_ :->: (_, ret)) = ret

tipo2strParam :: Tipo -> String
tipo2strParam TInt = "I"
tipo2strParam TDouble = "D"
tipo2strParam TString = "Ljava/lang/String;"
tipo2strParam TVoid = "V"

tipo2str :: Tipo -> String
tipo2str TInt = "i"
tipo2str TDouble = "d"
tipo2str TString = "a"
tipo2str TVoid = ""

tipoLocal :: Tipo -> String
tipoLocal TInt = "i"
tipoLocal TDouble = "d"
tipoLocal TString = "a"
tipoLocal _ = error "Tipo inválido para variável local"

metodoLeitura :: Tipo -> String
metodoLeitura TInt = "nextInt"
metodoLeitura TDouble = "nextDouble"
metodoLeitura TString = "nextLine"
metodoLeitura TVoid = error "Nao e possivel ler uma variavel void."

tiposParams :: [Var] -> String
tiposParams vars = concatMap (tipo2strParam . tipoVariavel) vars

largura :: Tipo -> Int
largura TDouble = 2
largura _ = 1

-- Atribui posições consecutivas aos parâmetros e às variáveis locais.
indexaVars :: Int -> [Var] -> [Var]
indexaVars _ [] = []
indexaVars n ((nome :#: (tipo, _)):vs) =
  (nome :#: (tipo, n)) : indexaVars (n + largura tipo) vs

procuraVar :: Id -> TabelaLocal -> Var
procuraVar nome [] = error ("Variavel sem indice no gerador: " ++ nome)
procuraVar nome (v:vs)
  | nomeVariavel v == nome = v
  | otherwise = procuraVar nome vs

procuraFun :: Id -> TabelaGlobal -> Funcao
procuraFun nome [] = error ("Funcao sem assinatura no gerador: " ++ nome)
procuraFun nome (f:fs)
  | nomeFuncao f == nome = f
  | otherwise = procuraFun nome fs

genOp :: Tipo -> String -> String
genOp _ [] = []
genOp t op = "\t" ++ tipo2str t ++ op ++ "\n"

genInt :: Int -> String
genInt i = "\tldc " ++ show i ++ "\n"

genDouble :: Double -> String
genDouble d = "\tldc2_w " ++ show d ++ "\n"

genStr :: String -> String
genStr s = "\tldc \"" ++ s ++ "\"\n"

relFlagDouble :: String -> String
relFlagDouble rel
  | rel == "gt" || rel == "ge" = "\tdcmpl\n"
  | otherwise = "\tdcmpg\n"

genRel :: Tipo -> Tipo -> String -> String -> String
genRel TInt TInt v rel = "\tif_icmp" ++ rel ++ " " ++ v ++ "\n"
genRel TDouble TDouble v rel = relFlagDouble rel ++ "\tif" ++ rel ++ " " ++ v ++ "\n"
genRel TString TString v rel = "\tinvokevirtual java/lang/String/compareTo(Ljava/lang/String;)I\n\tif" ++ rel ++ " " ++ v ++ "\n"
genRel _ _ _ _ = error "Tipos incompativeis em comparacao no gerador."

genExprL :: String -> TabelaLocal -> TabelaGlobal -> String -> String -> ExprL -> State Int String
genExprL c tab fun v f (And e1 e2) = do
  l1 <- novoLabel
  e1' <- genExprL c tab fun l1 f e1
  e2' <- genExprL c tab fun v f e2
  return (e1' ++ l1 ++ ":\n" ++ e2')
genExprL c tab fun v f (Or e1 e2) = do
  l1 <- novoLabel
  e1' <- genExprL c tab fun v l1 e1
  e2' <- genExprL c tab fun v f e2
  return (e1' ++ l1 ++ ":\n" ++ e2')
genExprL c tab fun v f (Not e) = genExprL c tab fun f v e
genExprL c tab fun v f (Rel e) = genExprR c tab fun v f e

genExprR :: String -> TabelaLocal -> TabelaGlobal -> String -> String -> ExprR -> State Int String
genExprR c tab fun v f rel = case rel of
  Req a b -> compara "eq" a b
  Rdif a b -> compara "ne" a b
  Rlt a b -> compara "lt" a b
  Rgt a b -> compara "gt" a b
  Rle a b -> compara "le" a b
  Rge a b -> compara "ge" a b
  where
    compara op a b = do
      (t1, a') <- genExpr c tab fun a
      (t2, b') <- genExpr c tab fun b
      return (a' ++ b' ++ genRel t1 t2 v op ++ "\tgoto " ++ f ++ "\n")

genExpr :: String -> TabelaLocal -> TabelaGlobal -> Expr -> State Int (Tipo, String)
genExpr _ _ _ (Lit s) = return (TString, genStr s)
genExpr _ _ _ (Const (CInt i)) = return (TInt, genInt i)
genExpr _ _ _ (Const (CDouble d)) = return (TDouble, genDouble d)
genExpr c tab fun (IntDouble e) = do{(_, e') <- genExpr c tab fun e; return (TDouble, e' ++ "\ti2d\n")}
genExpr c tab fun (DoubleInt e) = do{(_, e') <- genExpr c tab fun e; return (TInt, e' ++ "\td2i\n")}
genExpr c tab fun (Add e1 e2) = genBin c tab fun "add" e1 e2
genExpr c tab fun (Sub e1 e2) = genBin c tab fun "sub" e1 e2
genExpr c tab fun (Mul e1 e2) = genBin c tab fun "mul" e1 e2
genExpr c tab fun (Div e1 e2) = genBin c tab fun "div" e1 e2
genExpr c tab fun (Neg e) = do {(t, e') <- genExpr c tab fun e; return (t, e' ++ genOp t "neg")}

genExpr _ tab _ (IdVar nome) = do
  let v = procuraVar nome tab
  return (tipoVariavel v, "\t" ++ tipoLocal (tipoVariavel v) ++ "load " ++ show (indiceVariavel v) ++ "\n")

genExpr c tab fun (Chamada nome args) = do
  args' <- mapM (genExpr c tab fun) args
  let assinatura = procuraFun nome fun
  let codigoArgs = concatMap snd args'
  return (retornoFuncao assinatura, codigoArgs ++ "\tinvokestatic " ++ c ++ "/" ++ nome ++ "(" ++ tiposParams (parametrosFuncao assinatura) ++ ")" ++ tipo2strParam (retornoFuncao assinatura) ++ "\n")

genBin :: String -> TabelaLocal -> TabelaGlobal -> String -> Expr -> Expr -> State Int (Tipo, String)
genBin c tab fun op e1 e2 = do
  (t1, e1') <- genExpr c tab fun e1
  (_, e2') <- genExpr c tab fun e2
  return (t1, e1' ++ e2' ++ genOp t1 op)

genCmd :: String -> TabelaLocal -> TabelaGlobal -> Comando -> State Int String
genCmd c tab fun (If e b1 b2) = do
  lv <- novoLabel
  lf <- novoLabel
  fim <- novoLabel
  cond <- genExprL c tab fun lv lf e
  thenCode <- genBloco c tab fun b1
  elseCode <- genBloco c tab fun b2
  return (cond ++ lv ++ ":\n" ++ thenCode ++ "\tgoto " ++ fim ++ "\n" ++
    lf ++ ":\n" ++ elseCode ++ fim ++ ":\n")

genCmd c tab fun (While e b) = do
  inicio <- novoLabel
  lv <- novoLabel
  lf <- novoLabel
  cond <- genExprL c tab fun lv lf e
  corpo <- genBloco c tab fun b
  return (inicio ++ ":\n" ++ cond ++ lv ++ ":\n" ++ corpo ++ "\tgoto " ++ inicio ++ "\n" ++ lf ++ ":\n")

genCmd c tab fun (Atrib nome e) = do
  (_, codigo) <- genExpr c tab fun e
  let v = procuraVar nome tab
  return (codigo ++ "\t" ++ tipoLocal (tipoVariavel v) ++ "store " ++ show (indiceVariavel v) ++ "\n")

genCmd c tab fun (Imp e) = do
  (t, codigo) <- genExpr c tab fun e
  return ("\tgetstatic java/lang/System/out Ljava/io/PrintStream;\n" ++ codigo ++
    "\tinvokevirtual java/io/PrintStream/println(" ++ tipo2strParam t ++ ")V\n")

genCmd _ tab _ (Leitura nome) = do
  let var = procuraVar nome tab
      tipo = tipoVariavel var
  return ("\tnew java/util/Scanner\n\tdup\n\tgetstatic java/lang/System/in Ljava/io/InputStream;\n" ++
    "\tinvokespecial java/util/Scanner/<init>(Ljava/io/InputStream;)V\n" ++
    "\tinvokevirtual java/util/Scanner/" ++ metodoLeitura tipo ++ "()" ++ tipo2strParam tipo ++ "\n" ++
    "\t" ++ tipoLocal (tipo) ++ "store " ++ show (indiceVariavel var) ++ "\n") 

genCmd _ _ _ (Ret Nothing) = return "\treturn\n"

genCmd c tab fun (Ret (Just e)) = do
  (t, codigo) <- genExpr c tab fun e
  return (codigo ++ genOp t "return")

genCmd c tab fun (Proc nome args) = do
  (tipo, codigo) <- genExpr c tab fun (Chamada nome args)
  let descarte = procPop tipo
  return (codigo ++ descarte)

procPop :: Tipo -> String
procPop TVoid = ""
procPop TDouble = "\tpop2\n"
procPop _ = "\tpop\n"

genBloco :: String -> TabelaLocal -> TabelaGlobal -> Bloco -> State Int String
genBloco _ _ _ [] = return ""
genBloco c tab fun cmds = do
  codigos <-mapM (genCmd c tab fun) cmds
  return (concat codigos)

genCab :: String -> String
genCab nome = ".class public " ++ nome ++ 
  "\n.super java/lang/Object\n\n.method public <init>()V\n\taload_0\n\tinvokenonvirtual java/lang/Object/<init>()V\n\treturn\n.end method\n\n"

genMainCab :: Int -> Int -> State Int String
genMainCab s l = return (".method public static main([Ljava/lang/String;)V" ++
  "\n\t.limit stack " ++ show s ++
  "\n\t.limit locals " ++ show l ++ "\n\n")

genFunCab :: Int -> Int -> Funcao -> State Int String
genFunCab s l (nome :->: (params, ret)) = 
  return(".method public static " ++ nome ++ "(" ++ tiposParams params ++ ")" ++ tipo2strParam ret ++
  "\n\t.limit stack " ++ show s ++
  "\n\t.limit locals " ++ show l ++ "\n\n")
  
gerar :: String -> Programa -> String
gerar nome p = fst $ runState (genProg nome p) 0

------------------------------------------------------------------------------------------------------------------

limitStack :: (TabelaLocal, TabelaGlobal, Bloco) -> Int
limitStack (tab, fun, bloco) = max 1 (limiteBloco bloco)
  where
    larguraTipo TDouble = 2
    larguraTipo TVoid = 0
    larguraTipo _ = 1

    tipoExpr (Lit _) = TString
    tipoExpr (Const (CInt _)) = TInt
    tipoExpr (Const (CDouble _)) = TDouble
    tipoExpr (IdVar nome) = tipoVariavel (procuraVar nome tab)
    tipoExpr (Chamada nome _) = retornoFuncao (procuraFun nome fun)
    tipoExpr (IntDouble _) = TDouble
    tipoExpr (DoubleInt _) = TInt
    tipoExpr (Neg expr) = tipoExpr expr
    tipoExpr (Add expr _) = tipoExpr expr
    tipoExpr (Sub expr _) = tipoExpr expr
    tipoExpr (Mul expr _) = tipoExpr expr
    tipoExpr (Div expr _) = tipoExpr expr

    limiteExpr (Lit _) = 1
    limiteExpr (Const (CInt _)) = 1
    limiteExpr (Const (CDouble _)) = 2
    limiteExpr (IdVar nome) = larguraTipo (tipoVariavel (procuraVar nome tab))
    limiteExpr (IntDouble expr) = max (limiteExpr expr) 2
    limiteExpr (DoubleInt expr) = max (limiteExpr expr) 1
    limiteExpr (Neg expr) = limiteExpr expr
    limiteExpr (Add e1 e2) = limiteBinaria e1 e2
    limiteExpr (Sub e1 e2) = limiteBinaria e1 e2
    limiteExpr (Mul e1 e2) = limiteBinaria e1 e2
    limiteExpr (Div e1 e2) = limiteBinaria e1 e2
    limiteExpr (Chamada nome args) =
      let (palavrasArgs, picoArgs) = foldl acumulaArgumento (0, 0) args
          larguraRetorno = larguraTipo (retornoFuncao (procuraFun nome fun))
      in max larguraRetorno (max palavrasArgs picoArgs)

    limiteBinaria e1 e2 =
      max (limiteExpr e1) (larguraTipo (tipoExpr e1) + limiteExpr e2)

    acumulaArgumento (palavrasUsadas, pico) expr =
      ( palavrasUsadas + larguraTipo (tipoExpr expr)
      , max pico (palavrasUsadas + limiteExpr expr)
      )

    limiteRelacao rel = case rel of
      Req a b -> limiteComparacao a b
      Rdif a b -> limiteComparacao a b
      Rlt a b -> limiteComparacao a b
      Rgt a b -> limiteComparacao a b
      Rle a b -> limiteComparacao a b
      Rge a b -> limiteComparacao a b

    limiteComparacao e1 e2 =
      max (limiteExpr e1) (larguraTipo (tipoExpr e1) + limiteExpr e2)

    limiteLogica expr = case expr of
      Rel rel -> limiteRelacao rel
      And e1 e2 -> max (limiteLogica e1) (limiteLogica e2)
      Or e1 e2 -> max (limiteLogica e1) (limiteLogica e2)
      Not e -> limiteLogica e

    limiteBloco = maximum . (0 :) . map limiteComando

    limiteComando comando = case comando of
      If cond blocoThen blocoElse ->
        maximum [limiteLogica cond, limiteBloco blocoThen, limiteBloco blocoElse]
      While cond corpo -> max (limiteLogica cond) (limiteBloco corpo)
      Atrib _ expr -> limiteExpr expr
      Leitura _ -> 3
      Imp expr -> 1 + limiteExpr expr
      Ret Nothing -> 0
      Ret (Just expr) -> limiteExpr expr
      Proc nome args -> limiteExpr (Chamada nome args)

limitLocals :: TabelaLocal -> Int
limitLocals tab = max 1 (maximum (0 : map limiteVariavel tab))
  where
    limiteVariavel var = indiceVariavel var + largura (tipoVariavel var)

genProg :: String -> Programa -> State Int String
genProg c (Prog fun corpos varsMain blocoMain) = do
  mainCode <- genMain c fun varsMain blocoMain
  funCodes <- mapM (genFun c fun corpos) fun
  return (genCab c ++ mainCode ++ concat funCodes)

genMain :: String -> TabelaGlobal -> TabelaLocal -> Bloco -> State Int String
genMain c fun tab bloco = do
  let vars = indexaVars 1 tab
      ls = limitStack (vars, fun, bloco)
      ll = limitLocals vars
  cab <- genMainCab ls ll
  codigo <- genBloco c vars fun bloco
  return (cab ++ codigo ++ "\treturn\n.end method\n\n")

genFun :: String -> TabelaGlobal -> [(Id, [Var], Bloco)] -> Funcao -> State Int String
genFun c fun corpos funcao =
  case procuraCorpoFun (nomeFuncao funcao) corpos of
    Just (tab, bloco) -> do
      let vars = indexaVars 0 tab
          ls = limitStack (vars, fun, bloco)
          ll = limitLocals vars
      cab <- genFunCab ls ll funcao
      codigo <- genBloco c vars fun bloco
      let retornoFinal = if retornoFuncao funcao == TVoid then "\treturn\n" else ""
      return (cab ++ codigo ++ retornoFinal ++ ".end method\n\n")
    Nothing -> return ""

procuraCorpoFun :: Id -> [(Id, [Var], Bloco)] -> Maybe ([Var], Bloco)
procuraCorpoFun _ [] = Nothing
procuraCorpoFun alvo ((nome, locais, comandos):resto)
  | alvo == nome = Just (locais, comandos)
  | otherwise = procuraCorpoFun alvo resto
