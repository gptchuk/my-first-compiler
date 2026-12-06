module Token where

data Token
  -- Identificador
  = TkIdentifier String
  
  -- Literais
  | TkInt Int
  | TkDouble Double
  | TkString String

  -- Tipos
  | TkIntType
  | TkDoubleType
  | TkStringType
  | TkVoid

  -- Estruturas de controle
  | TkIf
  | TkElse
  | TkWhile
  | TkReturn

  --Entrada e saida
  | TkRead
  | TkPrint

  -- Op. Aritimeticos
  | TkPlus
  | TkMinus
  | TkMult
  | TkDiv

  -- Op. Relacionais
  | TkEqual
  | TkNotEqual
  | TkLess
  | TkGreater
  | TkLessEqual
  | TkGreaterEqual

  -- Op. Logicos
  | TkAnd
  | TkOr
  | TkNot

  -- Atribuicao
  | TkAssign

  -- Delimitadores
  | TkLParen
  | TkRParen
  | TkLBrace
  | TkRBrace
  | TkComma
  | TkSemicolon

  deriving (Show, Eq)