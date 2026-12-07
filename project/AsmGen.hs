module AsmGen (gerar) where

import AST
import Semantic ( TabelaLocal, TabelaGlobal)
import Control.Monad.State

novoLabel :: State Int String 
novoLabel = do {n <- get; put (n+1); return ("l"++show n)}

genCab :: String -> [String]
genCab nome = return (".class public " ++ nome ++ 
                      "\n.super java/lang/Object\n\n.method public <init>()V\n\taload_0\n\tinvokenonvirtual java/lang/Object/<init>()V\n\treturn\n.end method\n\n")

genMainCab :: Int -> Int -> [String]
genMainCab s l = return (".method public static main([Ljava/lang/String;)V" ++
                         "\n\t.limit stack " ++ show s ++
                         "\n\t.limit locals " ++ show l ++ "\n\n")

tipoVariavel :: Var -> Tipo
tipoVariavel (_ :#: (tipo, _)) = tipo

tiposParams :: [Var] -> String
tiposParams [] = ""
tiposParams (v:vs) = (tipo2strParam (tipoVariavel v)) ++ tiposParams vs

tipo2strParam :: Tipo -> String
tipo2strParam t | t == TInt = "I"
            | t == TDouble = "D"
            | t == TString = "Ljava/lang/String;"
            | t == TVoid = "V"

tipo2str :: Tipo -> String
tipo2str t | t == TInt = "i"
            | t == TDouble = "d"
            | t == TString = "a"
            | t == TVoid = ""

genOp :: Tipo -> String -> String
genOp _ [] = []
genOp t op = "\t" ++ tipo2str t ++ op ++ "\n"

genFunCab :: String -> Tipo -> [Var] -> Int -> Int -> Bloco -> [String]
genFunCab nome ret params s l bloco = do
  bloco' <- genBloco c tab fun bloco
  return (".method public static"++nome++"("++ tiposParams params ++")" ++ tipo2strParam ret ++
    "\n\t.limit stack " ++ show s ++
    "\n\t.limit locals " ++ show l ++ "\n\n" ++
    bloco' ++
    genOp ret "return")

genInt :: Int -> String
genInt i = "\tldc " ++ show i ++ "\n"  -- arredonda em direção ao zero no caso da coerção DoubleInt

genDouble :: Double -> String
genDouble d = "\tldc2_w " ++ show d ++ "\n"

genStr :: String -> String
genStr s = "\tldc " ++ s ++ "\n"

relFlagDouble :: String -> String
relFlagDouble rel | rel == "gt" || rel == "ge" = "\tdcmpl\n"
                  | otherwise = "\tdcmpg\n"

genRel :: Tipo -> Tipo -> String -> String -> String
-- como genRel recebe os tipos das expressões após a coerção,
-- receber os dois tipos é redundância, mas mantive por que estava no código de exemplo
genRel TInt TInt v rel = "\tif_icmp"++rel++" "++v++"\n"
genRel TDouble TDouble v rel = relFlagDouble rel ++"\tif"++rel++" "++v++"\n"

genExprL :: t1 -> t2 -> t3 -> String -> String -> ExprL -> State Int String
genExprL c tab fun v f (And e1 e2) = do {l1 <- novoLabel; e1' <- genExprL c tab fun l1 f e1; e2' <- genExprL c tab fun v f e2; return (e1'++l1++":\n"++e2')}
genExprL c tab fun v f (Or e1 e2)  = do {l1 <- novoLabel; e1' <- genExprL c tab fun v l1 e1; e2' <- genExprL c tab fun v f e2; return (e1'++l1++":\n"++e2')}
genExprL c tab fun v f (Not e) = genExprL c tab fun f v e
genExprL c tab fun v f (Rel e) = genExprR c tab fun v f e

genExprR :: t1 -> t2 -> t3 -> String -> String -> ExprR -> State Int String
genExprR c tab fun v f (Req e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1'++e2'++genRel t1 t2 v "eq"++"\tgoto "++f++"\n")}
genExprR c tab fun v f (Rdif e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1'++e2'++genRel t1 t2 v "ne"++"\tgoto "++f++"\n")}
genExprR c tab fun v f (Rlt e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1'++e2'++genRel t1 t2 v "lt"++"\tgoto "++f++"\n")}
genExprR c tab fun v f (Rgt e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1'++e2'++genRel t1 t2 v "gt"++"\tgoto "++f++"\n")}
genExprR c tab fun v f (Rle e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1'++e2'++genRel t1 t2 v "le"++"\tgoto "++f++"\n")}
genExprR c tab fun v f (Rge e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2,e2') <- genExpr c tab fun e2; return (e1'++e2'++genRel t1 t2 v "ge"++"\tgoto "++f++"\n")}

genExpr :: t1 -> t2 -> t3 -> Expr -> State Int (Tipo, String)
genExpr c tab fun (Lit s) = return (TString, genStr s)
genExpr c tab fun (Const (CInt i)) = return (TInt, genInt i)
genExpr c tab fun (Const (CDouble d)) = return (TDouble, genDouble d)
genExpr c tab fun (IntDouble e) = do{(t, e') <- genExpr c tab fun e; return (TDouble, e' ++ "\ti2d\n")}
genExpr c tab fun (DoubleInt e) = do{(t, e') <- genExpr c tab fun e; return (TInt, e' ++ "\td2i\n")}
genExpr c tab fun (Add e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2, e2') <- genExpr c tab fun e2; return (t1, e1' ++ e2' ++ genOp t1 "add")}
genExpr c tab fun (Sub e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2, e2') <- genExpr c tab fun e2; return (t1, e1' ++ e2' ++ genOp t1 "sub")}
genExpr c tab fun (Mul e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2, e2') <- genExpr c tab fun e2; return (t1, e1' ++ e2' ++ genOp t1 "mul")}
genExpr c tab fun (Div e1 e2) = do {(t1, e1') <- genExpr c tab fun e1; (t2, e2') <- genExpr c tab fun e2; return (t1, e1' ++ e2' ++ genOp t1 "div")}
genExpr c tab fun (Neg e) = do {(t, e') <- genExpr c tab fun e; return (t, e' ++ genOp t "neg")}


genCmd :: t1 -> t2 -> t3 -> Comando -> a
genCmd c tab fun (While e b) = do {
  li <- novoLabel; lv <- novoLabel; lf <- novoLabel;
  e' <- genExprL c tab fun lv lf e;
  b' <- genBloco c tab fun b;
  return (li++":\n"++e'++lv++":\n"++b'++"\tgoto "++li++"\n"++lf++":\n")
}
genCmd c tab fun (Ret Nothing) = return ("\treturn\n");
genCmd c tab fun (Ret (Just r)) = return ()

genBloco :: t1 -> t2 -> t3 -> String -> b
genBloco c tab fun [] = []
genBloco c tab fun b = 

-- todo

gerar :: String -> Programa -> [String]
gerar nome p = fst $ runState (genProg nome p) 0

genProg :: String -> Programa -> [String]
genProg nome p = do
  cabecalho <- genCab nome
  cabMain <- genMainCab 128 128
  blocoMain <- ""
  return (cabecalho ++ cabMain
          
        )
