module Main where

import System.Environment ( getArgs )
import System.FilePath ( takeFileName, takeExtension, dropExtension )
import Lexer ( alexScanTokens )
import Parser ( parse )
import Semantic ( resultado, analisa )
-- import AsmGen ( gerar )
import ASTPrint ( imprimirPrograma )

main :: IO ()
main = do
    args <- getArgs
    case args of
        [path] -> do
            let nome = dropExtension (takeFileName path)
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
                    print ast
                    putStr "\n"                    
                    putStr mensagens
                    putStrLn "\nAST analisada: (Análise Semântica)\n"
                    print astAnalisada
                    -- if houveErro
                    --     then putStr "\nO assembly não foi gerado."
                    --     else do
                    --         let asmGerado = gerar nome astAnalisada
                    --         writeFile (nome ++ ".j") asmGerado
                    --         putStr "\nSUCESSO: O assembly foi gerado."
            else
                putStrLn "Error: invalid file extension."

        _ -> putStrLn "Use example: ./compiler arquivo.j--_"
