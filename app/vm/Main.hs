module Main where

import System.Environment (getArgs)
import qualified Data.ByteString.Lazy as BS
import Language.Python.VM
import Language.Python.Types (PyValue(..))
import System.FilePath (takeExtension)
import System.Timeout (timeout)

main :: IO ()
main = do
    args <- getArgs
    case args of
        [inputFile] -> 
            if takeExtension inputFile == ".pyc"
                then do
                    content <- BS.readFile inputFile
                    putStrLn $ "Reading compiled file: " ++ inputFile
                    case deserialize content of
                        Left err -> putStrLn $ "Error reading compiled file: " ++ err
                        Right program -> do
                            putStrLn "Executing compiled program:"
                            result <- timeout 500000 (executeVM program)
                            case result of
                                Nothing -> putStrLn "Program timed out after 5 seconds"
                                Just (Left err) -> putStrLn $ "Runtime error: " ++ err
                                Just (Right values) -> mapM_ printValue values
                else putStrLn "Input file must have .pyc extension"
        _ -> putStrLn "Usage: glados-vm <compiled-file.pyc>"
  where
    printValue val = case val of
        PyNone -> return ()
        _ -> print val