module Semantic where
import AST

----------------------------------------------------------
data Result a = Result (Bool, String, a) deriving Show

instance Functor Result where
  fmap f (Result (b, s, a)) = Result (b, s, f a)  -- <$>

instance Applicative Result where
  pure a = Result (False, "", a)
  Result (b1, s1, f) <*> Result (b2, s2, x) = Result (b1 || b2, s1 <> s2, f x)   
  -- aplica função f no valor x e combina as idicações de erro

instance Monad Result where 
--  return a = Result (False, "", a)
  Result (b, s, a) >>= f = let Result (b', s', a') = f a in Result (b || b', s++s', a')
  
errorMsg s = Result (True, "Erro: "++s++"\n", ())
warningMsg s = Result (False, "Advertencia: "++s++"\n", ())

----------------------------------------------------------

-- Tabela global: assinaturas das funções.
type TabelaGlobal = [Funcao]

-- Tabela local: parâmetros e variáveis locais.
type TabelaLocal = [Var]

resultado :: Result a -> (Bool, String, a)
resultado (Result r) = r

tipoVariavel :: Var -> Tipo
tipoVariavel (_ :#: (tipo, _)) = tipo

nomeVariavel :: Var -> Id
nomeVariavel (nome :#: _) = nome

nomeFuncao :: Funcao -> Id
nomeFuncao (nome :->: _) = nome

parametrosFuncao :: Funcao -> [Var]
parametrosFuncao (_ :->: (params, _)) = params

atualizaIndicesParametros :: [Var] -> [Var]
atualizaIndicesParametros = zipWith atualizaIndice [0..]
  where
    atualizaIndice indice (nome :#: (tipo, _)) = nome :#: (tipo, indice)

atualizaIndicesFuncao :: Funcao -> Funcao
atualizaIndicesFuncao (nome :->: (params, tipo)) =
  nome :->: (atualizaIndicesParametros params, tipo)

retornoFuncao :: Funcao -> Tipo
retornoFuncao (_ :->: (_, tipo)) = tipo

procuraVariavel :: Id -> TabelaLocal -> Maybe Tipo
procuraVariavel _ [] = Nothing
procuraVariavel alvo (v:vs) =
  if nomeVariavel v == alvo then Just (tipoVariavel v)
  else procuraVariavel alvo vs

procuraFuncao :: Id -> TabelaGlobal -> Maybe Funcao
procuraFuncao _ [] = Nothing
procuraFuncao alvo (f:fs) =
  if nomeFuncao f == alvo then Just f
  else procuraFuncao alvo fs

aparece :: Id -> [Id] -> Bool
aparece _ [] = False
aparece alvo (x:xs) =
  (alvo == x) || aparece alvo xs

remove :: Id -> [Id] -> [Id]
remove _ [] = []
remove alvo (x:xs) =
  if alvo == x then remove alvo xs
  else x : remove alvo xs

verificaDuplicados :: String -> [Id] -> Result ()
verificaDuplicados _ [] = pure ()
verificaDuplicados categoria (nome:resto) =
  if aparece nome resto
    then do
      errorMsg (categoria ++ " '" ++ nome ++ "' declarada mais de uma vez.")
      verificaDuplicados categoria (remove nome resto)
    else verificaDuplicados categoria resto

verificaDuplicadosVariaveis :: TabelaLocal -> Result ()
verificaDuplicadosVariaveis tabela =
  verificaDuplicados "variável" (map nomeVariavel tabela)

verificaDuplicadosFuncoes :: TabelaGlobal -> Result ()
verificaDuplicadosFuncoes tabela =
  verificaDuplicados "função" (map nomeFuncao tabela)

verificaParametrosFuncoes :: TabelaGlobal -> Result ()
verificaParametrosFuncoes [] = pure ()
verificaParametrosFuncoes (funcao:resto) =
  do
    verificaDuplicados "parâmetro da função" (map nomeVariavel (parametrosFuncao funcao))
    verificaParametrosFuncoes resto

verificaQuantidadeArgumentos :: Id -> Int -> Int -> Result ()
verificaQuantidadeArgumentos nome quantidadeEsperada quantidadeRecebida =
  if quantidadeEsperada /= quantidadeRecebida
    then errorMsg ("quantidade incorreta de parâmetros na chamada da função '" ++ nome ++ "'.")
    else pure ()

verificaUsoInicializado :: TabelaLocal -> [Id] -> Id -> Result ()
verificaUsoInicializado locais inicializadas nome =
  case procuraVariavel nome locais of
    Nothing -> pure ()
    Just _
      | aparece nome inicializadas -> pure ()
      | otherwise -> errorMsg ("variável '" ++ nome ++ "' pode não ter sido inicializada.")

verificaInicializacaoExpr :: TabelaLocal -> [Id] -> Expr -> Result ()
verificaInicializacaoExpr _ _ (Const _) = pure ()
verificaInicializacaoExpr _ _ (Lit _) = pure ()
verificaInicializacaoExpr locais inicializadas (IdVar nome) = verificaUsoInicializado locais inicializadas nome
verificaInicializacaoExpr locais inicializadas (Chamada _ args) = mapM_ (verificaInicializacaoExpr locais inicializadas) args
verificaInicializacaoExpr locais inicializadas (IntDouble expr) = verificaInicializacaoExpr locais inicializadas expr
verificaInicializacaoExpr locais inicializadas (DoubleInt expr) = verificaInicializacaoExpr locais inicializadas expr
verificaInicializacaoExpr locais inicializadas (Neg expr) =       verificaInicializacaoExpr locais inicializadas expr

verificaInicializacaoExpr locais inicializadas (Add a b) = verificaExprsInicializadas locais inicializadas a b
verificaInicializacaoExpr locais inicializadas (Sub a b) = verificaExprsInicializadas locais inicializadas a b
verificaInicializacaoExpr locais inicializadas (Mul a b) = verificaExprsInicializadas locais inicializadas a b
verificaInicializacaoExpr locais inicializadas (Div a b) = verificaExprsInicializadas locais inicializadas a b

verificaExprsInicializadas :: TabelaLocal -> [Id] -> Expr -> Expr -> Result ()
verificaExprsInicializadas locais inicializadas a b = do
  verificaInicializacaoExpr locais inicializadas a
  verificaInicializacaoExpr locais inicializadas b

verificaInicializacaoRel :: TabelaLocal -> [Id] -> ExprR -> Result ()
verificaInicializacaoRel locais inicializadas (Rlt a b) = verificaExprsInicializadas locais inicializadas a b
verificaInicializacaoRel locais inicializadas (Rgt a b) = verificaExprsInicializadas locais inicializadas a b
verificaInicializacaoRel locais inicializadas (Rle a b) = verificaExprsInicializadas locais inicializadas a b
verificaInicializacaoRel locais inicializadas (Rge a b) = verificaExprsInicializadas locais inicializadas a b
verificaInicializacaoRel locais inicializadas (Req a b) = verificaExprsInicializadas locais inicializadas a b
verificaInicializacaoRel locais inicializadas (Rdif a b) = verificaExprsInicializadas locais inicializadas a b

verificaInicializacaoLogica :: TabelaLocal -> [Id] -> ExprL -> Result ()
verificaInicializacaoLogica locais inicializadas (Rel rel) = verificaInicializacaoRel locais inicializadas rel
verificaInicializacaoLogica locais inicializadas (And a b) = do
  verificaInicializacaoLogica locais inicializadas a
  verificaInicializacaoLogica locais inicializadas b
verificaInicializacaoLogica locais inicializadas (Or a b) = do
  verificaInicializacaoLogica locais inicializadas a
  verificaInicializacaoLogica locais inicializadas b
verificaInicializacaoLogica locais inicializadas (Not expr) = verificaInicializacaoLogica locais inicializadas expr

verificaInicializacaoBloco :: TabelaLocal -> [Id] -> Bloco -> Result (Maybe [Id])
verificaInicializacaoBloco _ inicializadas [] = pure (Just inicializadas)
verificaInicializacaoBloco locais inicializadas (comando:resto) = do
  caminhoSeguinte <- verificaInicializacaoComando locais inicializadas comando
  case caminhoSeguinte of
    Nothing -> pure Nothing
    Just inicializadas' -> verificaInicializacaoBloco locais inicializadas' resto

marcaInicializada :: TabelaLocal -> [Id] -> Id -> [Id]
marcaInicializada locais inicializadas nome
  | procuraVariavel nome locais == Nothing = inicializadas
  | aparece nome inicializadas = inicializadas
  | otherwise = nome : inicializadas

verificaInicializacaoComando :: TabelaLocal -> [Id] -> Comando -> Result (Maybe [Id])
verificaInicializacaoComando locais inicializadas comando =
  case comando of
    Atrib nome expr -> do
      verificaInicializacaoExpr locais inicializadas expr
      pure (Just (marcaInicializada locais inicializadas nome))

    Leitura nome -> pure (Just (marcaInicializada locais inicializadas nome))

    Imp expr -> do
      verificaInicializacaoExpr locais inicializadas expr
      pure (Just inicializadas)

    Ret Nothing -> pure Nothing
    
    Ret (Just expr) -> do
      verificaInicializacaoExpr locais inicializadas expr
      pure Nothing

    If cond blocoThen blocoElse -> do
      verificaInicializacaoLogica locais inicializadas cond
      caminhoThen <- verificaInicializacaoBloco locais inicializadas blocoThen
      caminhoElse <- verificaInicializacaoBloco locais inicializadas blocoElse
      pure (combinaCaminhos caminhoThen caminhoElse)

    While cond bloco -> do
      verificaInicializacaoLogica locais inicializadas cond
      _ <- verificaInicializacaoBloco locais inicializadas bloco
      pure (Just inicializadas)

    Proc _ args -> do
      mapM_ (verificaInicializacaoExpr locais inicializadas) args
      pure (Just inicializadas)

combinaCaminhos :: Maybe [Id] -> Maybe [Id] -> Maybe [Id]
combinaCaminhos Nothing caminho = caminho
combinaCaminhos caminho Nothing = caminho
combinaCaminhos (Just inicializadasThen) (Just inicializadasElse) = Just (intersecao inicializadasThen inicializadasElse)

intersecao :: [Id] -> [Id] -> [Id]
intersecao [] _ = []
intersecao (nome:nomes) outros
  | aparece nome outros = nome : intersecao nomes outros
  | otherwise = intersecao nomes outros

converteArgumentos :: Id -> [Var] -> [(Expr, Tipo)] -> Result [(Expr, Tipo)]
converteArgumentos _ [] _ = pure []
converteArgumentos _ _ [] = pure []
converteArgumentos nome (parametro:params) ((expr, tipo):args) = do
  convertido <- coage ("parâmetro da função '" ++ nome ++ "'") (tipoVariavel parametro) expr tipo
  resto <- converteArgumentos nome params args
  pure (convertido : resto)

coage :: String -> Tipo -> Expr -> Tipo -> Result (Expr, Tipo)
coage contexto esperado expr recebido
  | esperado == recebido = pure (expr, esperado)
  | esperado == TDouble && recebido == TInt = pure (IntDouble expr, TDouble)
  | esperado == TInt && recebido == TDouble =
    do
      warningMsg (contexto ++ ": conversão de double para int.")
      pure (DoubleInt expr, TInt)
  | otherwise =
    do
      errorMsg (contexto ++ ": tipos incompatíveis.")
      pure (expr, recebido)

-- Analisa uma expressão e devolve a expressão reconstruída e seu tipo.
analisaExpr :: TabelaGlobal -> TabelaLocal -> Expr -> Result (Expr, Tipo)
analisaExpr _ _ (Const (CInt n)) = pure (Const (CInt n), TInt)
analisaExpr _ _ (Const (CDouble n)) = pure (Const (CDouble n), TDouble)
analisaExpr _ _ (Lit texto) = pure (Lit texto, TString)

analisaExpr _ locais (IdVar nome) =
  case procuraVariavel nome locais of
    Just tipo -> pure (IdVar nome, tipo)
    Nothing -> do
      errorMsg ("variável '" ++ nome ++ "' não declarada.")
      pure (IdVar nome, TVoid)

analisaExpr globais locais (Neg expr) = do
  (expr', tipo) <- analisaExpr globais locais expr
  case tipo of
    TInt    -> pure (Neg expr', TInt)
    TDouble -> pure (Neg expr', TDouble)
    _ -> do
      errorMsg "negação aritmética aplicada a expressão não numérica."
      pure (Neg expr', TVoid)

analisaExpr globais locais (IntDouble expr) = do
  (expr', tipo) <- analisaExpr globais locais expr
  case tipo of
    TInt    -> pure (IntDouble expr', TDouble)
    TDouble -> pure (expr', TDouble)
    _ -> do
      errorMsg "conversão para double aplicada a expressão não numérica."
      pure (IntDouble expr', TVoid)

analisaExpr globais locais (DoubleInt expr) = do
  (expr', tipo) <- analisaExpr globais locais expr
  case tipo of
    TDouble -> pure (DoubleInt expr', TInt)
    TInt    -> pure (expr', TInt)
    _ -> do
      errorMsg "conversão para int aplicada a expressão não numérica."
      pure (DoubleInt expr', TVoid)

analisaExpr globais locais (Add a b) = analisaBinaria globais locais Add a b
analisaExpr globais locais (Sub a b) = analisaBinaria globais locais Sub a b
analisaExpr globais locais (Mul a b) = analisaBinaria globais locais Mul a b
analisaExpr globais locais (Div a b) = analisaBinaria globais locais Div a b

analisaExpr globais locais (Chamada nome args) = do
  argsAnalisados <- mapM (analisaExpr globais locais) args
  case procuraFuncao nome globais of
    Nothing -> do
      errorMsg ("função '" ++ nome ++ "' não declarada.")
      pure (Chamada nome (map fst argsAnalisados), TVoid)
    Just funcao -> do
      let params = parametrosFuncao funcao
      verificaQuantidadeArgumentos nome (length params) (length args)
      argsConvertidos <- converteArgumentos nome params argsAnalisados
      pure (Chamada nome (map fst argsConvertidos), retornoFuncao funcao)

analisaBinaria :: TabelaGlobal -> TabelaLocal -> (Expr -> Expr -> Expr) -> Expr -> Expr -> Result (Expr, Tipo)
analisaBinaria globais locais construtor a b = do
  (a', tipoA) <- analisaExpr globais locais a
  (b', tipoB) <- analisaExpr globais locais b
  case (tipoA, tipoB) of
    (TInt, TInt) -> pure (construtor a' b', TInt)
    (TDouble, TDouble) -> pure (construtor a' b', TDouble)
    (TInt, TDouble) -> pure (construtor (IntDouble a') b', TDouble)
    (TDouble, TInt) -> pure (construtor a' (IntDouble b'), TDouble)
    _ -> do
      errorMsg "operação aritmética com tipos incompatíveis."
      pure (construtor a' b', TVoid)

analisaRelacao :: TabelaGlobal -> TabelaLocal -> (Expr -> Expr -> ExprR) -> Expr -> Expr -> Result ExprR
analisaRelacao globais locais construtor a b = do
  (a', tipoA) <- analisaExpr globais locais a
  (b', tipoB) <- analisaExpr globais locais b
  case (tipoA, tipoB) of
    (TInt, TInt) -> pure (construtor a' b')
    (TDouble, TDouble) -> pure (construtor a' b')
    (TInt, TDouble) -> pure (construtor (IntDouble a') b')
    (TDouble, TInt) -> pure (construtor a' (IntDouble b'))
    (TString, TString) -> pure (construtor a' b')
    _ -> do
      errorMsg "expressão relacional com tipos incompatíveis."
      pure (construtor a' b')

analisaExprR :: TabelaGlobal -> TabelaLocal -> ExprR -> Result ExprR
analisaExprR g l (Req a b) = analisaRelacao g l Req a b
analisaExprR g l (Rdif a b) = analisaRelacao g l Rdif a b
analisaExprR g l (Rlt a b) = analisaRelacao g l Rlt a b
analisaExprR g l (Rgt a b) = analisaRelacao g l Rgt a b
analisaExprR g l (Rle a b) = analisaRelacao g l Rle a b
analisaExprR g l (Rge a b) = analisaRelacao g l Rge a b

analisaExprL :: TabelaGlobal -> TabelaLocal -> ExprL -> Result ExprL
analisaExprL g l (Rel rel) = Rel <$> analisaExprR g l rel
analisaExprL g l (And a b) = And <$> analisaExprL g l a <*> analisaExprL g l b
analisaExprL g l (Or a b) = Or <$> analisaExprL g l a <*> analisaExprL g l b
analisaExprL g l (Not expr) = Not <$> analisaExprL g l expr

analisaBloco :: TabelaGlobal -> TabelaLocal -> Tipo -> Bloco -> Result Bloco
analisaBloco globais locais retorno comandos =
  mapM (analisaComando globais locais retorno) comandos

analisaComando :: TabelaGlobal -> TabelaLocal -> Tipo -> Comando -> Result Comando
analisaComando g l _ (Atrib nome expr) = do
  (expr', tipoExpr) <- analisaExpr g l expr
  case procuraVariavel nome l of
    Nothing -> do
      errorMsg ("variável '" ++ nome ++ "' não declarada.")
      pure (Atrib nome expr')
    Just tipoVar -> do
      (exprConvertida, _) <- coage ("atribuição à variável '" ++ nome ++ "'") tipoVar expr' tipoExpr
      pure (Atrib nome exprConvertida)

analisaComando g l _ (Leitura nome) =
  case procuraVariavel nome l of
    Nothing -> do
      errorMsg ("variável '" ++ nome ++ "' não declarada.")
      pure (Leitura nome)
    Just _ -> pure (Leitura nome)

analisaComando g l _ (Imp expr) = do
  (expr', _) <- analisaExpr g l expr
  pure (Imp expr')

analisaComando _ _ retorno (Ret Nothing)
  | retorno == TVoid = pure (Ret Nothing)
  | otherwise = do
      errorMsg "função deveria retornar um valor."
      pure (Ret Nothing)

analisaComando g l retorno (Ret (Just expr)) = do
  (expr', tipoExpr) <- analisaExpr g l expr
  if retorno == TVoid
    then do
      errorMsg "função void não deve retornar um valor."
      pure (Ret (Just expr'))
    else do
      (exprConvertida, _) <- coage "retorno da função" retorno expr' tipoExpr
      pure (Ret (Just exprConvertida))

analisaComando g l retorno (If cond blocoThen blocoElse) = do
  cond' <- analisaExprL g l cond
  then' <- analisaBloco g l retorno blocoThen
  else' <- analisaBloco g l retorno blocoElse
  pure (If cond' then' else')

analisaComando g l retorno (While cond bloco) = do
  cond' <- analisaExprL g l cond
  bloco' <- analisaBloco g l retorno bloco
  pure (While cond' bloco')

analisaComando g l _ (Proc nome args) = do
  (chamada', _) <- analisaExpr g l (Chamada nome args)
  case chamada' of
    Chamada _ args' ->
      case procuraFuncao nome g of
        Just funcao
          | retornoFuncao funcao /= TVoid -> do
              errorMsg ("função '" ++ nome ++ "' não pode ser chamada como procedimento.")
              pure (Proc nome args')
          | otherwise -> pure (Proc nome args')
        Nothing -> pure (Proc nome args')
    _ -> pure (Proc nome args)
    
separaPrefixo :: Int -> [a] -> ([a], [a])
separaPrefixo 0 xs = ([], xs)
separaPrefixo _ [] = ([], [])
separaPrefixo n (x:xs) =
  let (prefixo, resto) = separaPrefixo (n - 1) xs
  in (x : prefixo, resto)

analisaCorpo :: TabelaGlobal -> (Id, TabelaLocal, Bloco) -> Result (Id, TabelaLocal, Bloco)
analisaCorpo funcoes (nome, varsLocais, comandos) =
  case procuraFuncao nome funcoes of
    Nothing -> do
      errorMsg ("corpo da função '" ++ nome ++ "' sem declaração correspondente.")
      verificaDuplicadosVariaveis varsLocais
      comandos' <- analisaBloco funcoes varsLocais TVoid comandos
      pure (nome, varsLocais, comandos')
    Just funcao -> do
      let params = parametrosFuncao funcao
      let (possiveisParametros, restoLocais) = separaPrefixo (length params) varsLocais
      let locaisExistentesCorrigidos
            | map nomeVariavel possiveisParametros == map nomeVariavel params = restoLocais
            | otherwise = varsLocais
      let locais = params ++ locaisExistentesCorrigidos
      verificaDuplicadosVariaveis locais

        -- verifica inicialização em todos os comando do corpo da função
      _ <- verificaInicializacaoBloco locais (map nomeVariavel params) comandos 

      comandos' <- analisaBloco funcoes locais (retornoFuncao funcao) comandos
      verificaRetorno nome (retornoFuncao funcao) comandos'
      pure (nome, locais, comandos')

verificaRetorno :: Id -> Tipo -> Bloco -> Result ()
verificaRetorno _ TVoid _ = pure ()
verificaRetorno nome tipo comandos =
  if garanteRetorno comandos
    then pure ()
    else errorMsg ("função '" ++ nome ++ "' de tipo " ++ tipoTexto tipo ++ " não possui retorno.")

tipoTexto :: Tipo -> String
tipoTexto TInt = "int"
tipoTexto TDouble = "double"
tipoTexto TString = "string"
tipoTexto TVoid = "void"

garanteRetorno :: Bloco -> Bool
garanteRetorno [] = False
garanteRetorno (comando:resto) =
  case comando of
    Ret (Just _) -> True
    If _ blocoThen blocoElse ->
      (garanteRetorno blocoThen && garanteRetorno blocoElse) ||
      garanteRetorno resto
    _ -> garanteRetorno resto

-- Entrada da análise semântica.
analisa :: Programa -> Result Programa
analisa (Prog funcoes corpos varsMain blocoMain) = do
  let funcoesAtualizadas = map atualizaIndicesFuncao funcoes
  verificaDuplicadosFuncoes funcoesAtualizadas
  verificaParametrosFuncoes funcoesAtualizadas
  verificaDuplicadosVariaveis varsMain
  corpos' <- mapM (analisaCorpo funcoesAtualizadas) corpos
  
    -- verifica inicialização em todos os comando do corpo da função
  _ <- verificaInicializacaoBloco varsMain [] blocoMain
  blocoMain' <- analisaBloco funcoesAtualizadas varsMain TVoid blocoMain
  pure (Prog funcoesAtualizadas corpos' varsMain blocoMain')
