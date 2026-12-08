# My First Compiler
> Project developed as part of the Compilers course in the Computer Science bachelor's program at UDESC

## Stack
- Haskell
- Alex
- Happy

## Sumary
- [First Stage](#first-stage)
    - [Lexical Analyzer](#generate-the-lexical-analyzer)
    - [Syntactic Analyzer (Parser)](#generate-the-parser-syntactic-analyzer)
- [Second Stage](#second-stage)
- [Third Stage](#third-stage)
    - [From Jasmin Assembly to ByteCode Java](#from-jasmin-assembly-to-bytecode-java)
- [Build and Run](#build-and-run-compiler)
    - [Build commands](#build-commands)
    - [Instruction to execute the compiler](#instruction-to-execute-the-compiler)
    - [All analyzers commands on one line, for convenience](#all-analyzers-commands-on-one-line-for-convenience)
- [From Jasmin Assembly to ByteCode Java](#from-jasmin-assembly-to-bytecode-java)

## First Stage
> Implementing the lexical and syntactic analyzers.

### Generate the lexical analyzer
> we will use the Alex tool.\
https://haskell-alex.readthedocs.io/en/latest/about.html

> Generate lexer :
```
alex -o Lexer.hs lexer.x
```

### Generate the parser (syntactic analyzer)
> we will use the Happy tool.\
https://haskell-happy.readthedocs.io/en/latest/

> Generate parser :
```
happy --ghc -o Parser.hs parser.y
```

## Second Stage
Integration of the semantic analyzer module (`Semantic.hs`)

## Third Stage
Integration of the assembly generator module (`AsmGen.hs`)

## Build and Run compiler
#### Build commands:
```
alex -o Lexer.hs lexer.x
happy --ghc -o Parser.hs parser.y
ghc Main.hs -o compiler
```
> generate lexer and parser modules and compile haskell program

#### Instruction to execute the compiler:
```
./compiler filename.j--_
```
> Call the compiler with a filename passed as a parameter.Example:

#### All analyzers commands on one line, for convenience:
```
clear; alex -o Lexer.hs lexer.x; happy --ghc -o Parser.hs parser.y; ghc Main.hs -o compiler; ./compiler filename.j--_;
```

### From Jasmin Assembly to ByteCode Java
```
java -jar jasmin.jar filename.j
java filename
```
> Compile `.j` to `.class` and Execute bytecode
