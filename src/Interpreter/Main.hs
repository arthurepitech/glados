module Interpreter.Main where

import System.Environment (getArgs)
import System.IO
import System.Exit (exitSuccess)
import Control.Monad (forever)
import qualified Language.C.Interpreter as C
import qualified Language.Lisp.Interpreter as Lisp
import qualified Language.Python.Interpreter as Python

data Language = C | Lisp | Python deriving Show

-- Menu principal
showMenu :: IO Language
showMenu = do
    putStrLn "\nGlados Language Interpreter"
    putStrLn "=========================="
    putStrLn "1. C"
    putStrLn "2. Lisp"
    putStrLn "3. Python"
    putStrLn "4. Exit"
    putStr "Choose a language (1-4): "
    hFlush stdout
    choice <- getLine
    case choice of
        "1" -> return C
        "2" -> return Lisp
        "3" -> return Python
        "4" -> exitSuccess
        _ -> do
            putStrLn "Invalid choice. Please try again."
            showMenu

-- Menu spécifique à chaque langage
languageMenu :: Language -> IO ()
languageMenu lang = do
    putStrLn $ "\n" ++ show lang ++ " Interpreter"
    putStrLn "=================="
    putStrLn "1. Interactive mode"
    putStrLn "2. Load file"
    putStrLn "3. Back to main menu"
    putStr "Choose an option (1-3): "
    hFlush stdout
    choice <- getLine
    case (lang, choice) of
        (C, "1") -> C.runRepl
        (Lisp, "1") -> Lisp.runRepl
        (C, "2") -> do
            putStr "Enter file path: "
            hFlush stdout
            file <- getLine
            C.runFile file
        (Lisp, "2") -> do
            putStr "Enter file path: "
            hFlush stdout
            file <- getLine
            content <- readFile file
            Lisp.runFile file content
        (Python, "1") -> Python.runRepl
        (Python, "2") -> do
            putStr "Enter file path: "
            hFlush stdout
            file <- getLine
            content <- readFile file
            Python.runFile file content
        (_, "3") -> return ()
        _ -> do
            putStrLn "Invalid choice. Please try again."
            languageMenu lang

-- Boucle principale du menu
menuLoop :: IO ()
menuLoop = forever $ do
    lang <- showMenu
    languageMenu lang

-- Traitement des arguments en ligne de commande
handleArgs :: [String] -> IO ()
handleArgs args = case args of
    ["-c"] -> C.runRepl
    ["-lisp"] -> do
        contents <- getContents
        Lisp.runFile "-" contents
    ["-python"] -> Python.runRepl
    ["-c", file] -> C.runFile file
    ["-lisp", file] -> do
        contents <- readFile file
        Lisp.runFile file contents
    ["-python", file] -> do
        contents <- readFile file
        Python.runFile file contents
    _ -> do
        putStrLn "Usage: glados-interpreter [-c|-lisp|-python] [file]"
        putStrLn "  -c            Use C interpreter"
        putStrLn "  -lisp         Use Lisp interpreter"
        putStrLn "  -python       Use Python interpreter"
        putStrLn "  [file]        Optional input file"
        putStrLn "  No args       Launch interactive menu"
        putStrLn "\nExamples:"
        putStrLn "  glados-interpreter -c file.c"
        putStrLn "  glados-interpreter -lisp file.scm"
        putStrLn "  cat file.c | glados-interpreter -c"
        putStrLn "  cat file.scm | glados-interpreter -lisp"

-- Point d'entrée principal
main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    args <- getArgs
    if null args
        then menuLoop
        else handleArgs args
