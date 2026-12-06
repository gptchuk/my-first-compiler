# My First Compiler
>

## Stack
- Haskell
- Alex
- Happy

## Sumary
- [Build and Run](#build-and-run)
- [First Stage](#first-stage)
- [Second Stage](#second-stage)

## First Stage
Implementing the lexical and syntactic analyzers.

### To generate the lexical analyzer, we will use the Alex tool.
https://haskell-alex.readthedocs.io/en/latest/about.html

### To generate the parser (syntactic analyzer), we will use the Happy tool.
https://haskell-happy.readthedocs.io/en/latest/

## Second Stage
Integration of the semantic analyzer module (`Semantic.hs`) into `Main.hs`.

## Build and Run

#### Build commands:
```
alex -o Lexer.hs lexer.x
happy --ghc -o Parser.hs parser.y
ghc Main.hs -o compiler
```
> generate lexer and parser modules and compile haskell program

#### Instruction for execution:
Call the compiler with a filename passed as a parameter.Example:
```
./compiler teste.j--_
```

#### All on one line, for convenience:
```
alex -o Lexer.hs lexer.x; happy --ghc -o Parser.hs parser.y; ghc Main.hs -o compiler; ./compiler teste.j--_;
```