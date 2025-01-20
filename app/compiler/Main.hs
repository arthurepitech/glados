module Main where

import System.Environment (getArgs)
import qualified Data.ByteString.Lazy as BS
import Language.Python.Compiler
import System.FilePath (replaceExtension)

main :: IO ()
main = do
    args <- getArgs
    case args of
        [inputFile] -> do
            content <- readFile inputFile
            case compilePython content of
                Left err -> putStrLn $ "Compilation error: " ++ err
                Right compiled -> do
                    let outputFile = replaceExtension inputFile ".pyc"
                    BS.writeFile outputFile (serialize compiled)
                    putStrLn $ "Compiled successfully to " ++ outputFile
        _ -> putStrLn "Usage: glados-compiler <input-file>"