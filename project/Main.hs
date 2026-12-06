module Main where

import System.Environment (getArgs)
import System.FilePath (takeExtension)
import Lexer ( alexScanTokens )
import Parser ( parse )
import Semantic ( resultado, analisa )

main :: IO ()
main = do
    args <- getArgs
    case args of
        [path] -> do
            let ext = takeExtension path
            if ext == ".j--_"
                then do
                    input <- readFile path
                    let tokens = alexScanTokens input
                    let ast = parse tokens
                    let (houveErro, mensagens, astAnalisada) = resultado (analisa ast)
                    putStr "\n\nAnálise Léxica:\n\n"
                    print tokens
                    putStr "\nAnálise Sintática:\n\n"
                    print ast;
                    putStr "\n"                    
                    putStr mensagens
                    putStrLn "\nAST analisada: (Análise Semântica)\n"
                    print astAnalisada
                else
                    putStrLn "Error: invalid file extension."

        _ -> putStrLn "Use example: ./compiler arquivo.j--_"