
{
module Lexer where

import Token

}

%wrapper "basic"

$digit  = 0-9
$letter  = [a-zA-Z]

-- Identificadores
@identifier = [a-zA-Z_][a-zA-Z0-9_]*

-- Literais
@integer = $digit+
@double  = $digit+\.$digit+
@string = \" [^\"\n]* \"

-- Espaços em branco
$white = [\ \t\n\r]

tokens :-

    $white+                         ; -- espaços em branco
    "//".*                          ; -- comentario uma linha

    -- Palavras reservadas: tipos
    "int"                           { \_ -> TkIntType }
    "double"                        { \_ -> TkDoubleType }
    "string"                        { \_ -> TkStringType }
    "void"                          { \_ -> TkVoid }

    -- Palavras reservadas: controle
    "if"                            { \_ -> TkIf }
    "else"                          { \_ -> TkElse }
    "while"                         { \_ -> TkWhile }
    "return"                        { \_ -> TkReturn }

    -- Palavras reservadas: entrada e saida
    "read"                          { \_ -> TkRead }
    "print"                         { \_ -> TkPrint }

    -- Operadores relacionais
    "=="                            { \_ -> TkEqual }
    "/="                            { \_ -> TkNotEqual }
    "<="                            { \_ -> TkLessEqual }
    ">="                            { \_ -> TkGreaterEqual }
    "<"                             { \_ -> TkLess }
    ">"                             { \_ -> TkGreater }

    -- Operadores logicos
    "&&"                            { \_ -> TkAnd }
    "||"                            { \_ -> TkOr }
    "!"                             { \_ -> TkNot }

    -- Operadores aritmeticos
    "+"                             { \_ -> TkPlus }
    "-"                             { \_ -> TkMinus }
    "*"                             { \_ -> TkMult }
    "/"                             { \_ -> TkDiv }

    -- Atribuicao
    "="                             { \_ -> TkAssign }

    -- Delimitadores
    "("                             { \_ -> TkLParen }
    ")"                             { \_ -> TkRParen }
    "{"                             { \_ -> TkLBrace }
    "}"                             { \_ -> TkRBrace }
    ","                             { \_ -> TkComma }
    ";"                             { \_ -> TkSemicolon }

    -- Literais
    @double                         { \s -> TkDouble (read s) }
    @integer                        { \s -> TkInt (read s) }
    @string                         { \s -> TkString (drop 1 (take (length s - 1) s))} -- remove os literais \" do começo e fim, passando para o token apenas a string reconhecida

    -- Identificadores
    @identifier                     { \s -> TkIdentifier s }
    
    -- Identificar erro
    .                               { \s -> error ("Caractere nao reconhecido: " ++ show s) }
