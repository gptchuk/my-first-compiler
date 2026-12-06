{
module Parser where

import Token
import AST
import qualified Lexer as L

}

%name parse Program
%tokentype { Token }
%error { parseError }

%token 
  intType       {TkIntType}
  doubleType    {TkDoubleType}
  stringType    {TkStringType}
  void          {TkVoid}

  if            {TkIf}
  else          {TkElse}
  while         {TkWhile}
  return        {TkReturn}

  read          {TkRead}
  print         {TkPrint}

  '=='          {TkEqual}
  '!='          {TkNotEqual}
  '<='          {TkLessEqual}
  '>='          {TkGreaterEqual}
  '<'           {TkLess}
  '>'           {TkGreater}

  '&&'          {TkAnd}
  '||'          {TkOr}
  '!'           {TkNot}

  '+'           {TkPlus}
  '-'           {TkMinus}
  '*'           {TkMult}
  '/'           {TkDiv}

  '='           {TkAssign}

  '('           {TkLParen}
  ')'           {TkRParen}
  '{'           {TkLBrace}
  '}'           {TkRBrace}
  ','           {TkComma}
  ';'           {TkSemicolon}

  double        {TkDouble $$}
  int           {TkInt $$}
  string        {TkString $$}
  id            {TkIdentifier $$}

-----------------------------------------------------------
-- Precedecia e associatividade
%left '||' '&&' -- possuem a mesma precedência e associatividade à esquerda.
%right '!'  -- negação lógica: possui precedência maior que && e ||
%nonassoc '<' '>' '<=' '>=' '==' '!='
%left '+' '-'
%left '*' '/'
%right UMINUS -- negação aritmética unária: x= -a; x= -(a+b); x= -a*b;


-----------------------------------------------------------
%%
Program  -- Prog [ Funcao ] [( Id , [ Var ] , Bloco )] [ Var ] Bloco
    : FuncList MainBlock    { let (fs, bs) = unzip $1; (vs, cs) = $2 in Prog fs bs vs cs }
    | MainBlock             { let (vs, cs) = $1 in Prog [] [] vs cs }

FuncList
    : FuncList Func     { $1 ++ [$2]}
    | Func              { [$1] }

Func  -- Id :->: ([ Var ], Tipo )
    : ReturnType id '(' FormalParams ')' MainBlock
        {let (vs, cs) = $6 in ($2 :->: ($4, $1), ($2, $4 ++ vs, cs))}
    | ReturnType id '(' ')' MainBlock
        {let (vs, cs) = $5 in ($2 :->: ([], $1) , ($2, vs, cs)) }

ReturnType
    : Type          { $1 }
    | void          { TVoid }

FormalParams
    : FormalParams ',' FormalParameter  { $1 ++ [$3] }
    | FormalParameter                   { [$1] }

FormalParameter  -- Id :#: ( Tipo , Int )
    : Type id       { $2 :#: ($1 , 0) }

MainBlock
    : '{' Statements CmdList '}'    { ($2, $3) }
    | '{' CmdList '}'               { ([], $2) }

Statements
    : Statements statement      { $1 ++ $2 }
    | statement                 { $1 }

statement
    : Type idList ';'     { map (\id -> id :#: ($1, 0)) $2 }

Type
    : intType           { TInt }
    | doubleType        { TDouble }
    | stringType        { TString }

idList
    : idList ',' id         { $1 ++ [$3] }
    | id                    { [$1] }

Block  -- [ Comando ]
    : '{' CmdList '}'   { $2 }

CmdList
    : CmdList Cmd       { $1 ++ [$2] }
    |                   { [] }

Cmd
    : CmdIf         { $1 }
    | CmdWhile      { $1 }
    | CmdAssign     { $1 }
    | CmdPrint      { $1 }
    | CmdRead       { $1 }
    | Return        { $1 }
    | CallProc      { $1 }

CmdIf
    : if '(' ExprL ')' Block                { If $3 $5 [] }
    | if '(' ExprL ')' Block else Block     { If $3 $5 $7 }

CmdWhile
    : while '(' ExprL ')' Block             { While $3 $5 }

CmdAssign
    : id '=' Expr ';'                       { Atrib $1 $3 }

CmdPrint
    : print '(' Expr ')' ';'                { Imp $3 }

CmdRead
    : read '(' id ')' ';'       { Leitura $3 }

Return
    : return Expr ';'           { Ret (Just $2) }
    | return ';'                { Ret Nothing }

CallProc : id '(' Agrs ')' ';'       { Proc $1 $3 }

CallFunc : id '(' Agrs ')'           { Chamada $1 $3 }

Agrs
    : RealParams    { $1 }
    |               { [] }

RealParams
    : RealParams ',' Expr       { $1 ++ [$3] }
    | Expr                      { [$1] }

Const
    : double    { CDouble $1}
    | int       { CInt $1 }

Expr
    : Expr '+' Expr             { Add $1 $3 }
    | Expr '-' Expr             { Sub $1 $3 }
    | Expr '*' Expr             { Mul $1 $3 }
    | Expr '/' Expr             { Div $1 $3 }
    | '-' Expr     %prec UMINUS { Neg $2 }
    | Const                     { Const $1 }
    | id                        { IdVar $1 }
    | CallFunc                  { $1 }
    | string                    { Lit $1 }
    | '(' doubleType ')' Expr  %prec UMINUS { IntDouble $4 }
    | '(' intType ')' Expr     %prec UMINUS { DoubleInt $4 }
    | '(' Expr ')'              { $2 }

ExprL
    : '(' ExprL ')'    { $2 }
    | '!' ExprL        {Not $2}
    | ExprLBin         { $1 }
    | ExprR            {Rel $1}
    
ExprLBin
    : ExprL '&&' ExprL {And $1 $3}
    | ExprL '||' ExprL {Or $1 $3}

ExprR
    : Expr '==' Expr  { Req $1 $3 }
    | Expr '!=' Expr  { Rdif $1 $3 }
    | Expr '<' Expr   { Rlt $1 $3 }
    | Expr '>' Expr   { Rgt $1 $3 }
    | Expr '<=' Expr  { Rle $1 $3 }
    | Expr '>=' Expr  { Rge $1 $3 }

-----------------------------------------------------------

{
parseError :: [Token] -> a
parseError s = error ("Parse error:" ++ show s)

main = do
    putStr "Expressão:"
    s <- getLine
    let a = parse (L.alexScanTokens s)
    print a
}