module Interpreter.Main where

import System.Environment (getArgs)
import System.IO
import System.Exit (exitSuccess)
import Control.Monad (forever, void, when)
import qualified Language.Python.Interpreter as Python
import qualified Data.Map as Map

import Language.Python.Types
import Language.Python.Parser (parsePython)
import Language.Python.VM.Types
import Language.Python.VM.Executor (executeVM)
import Language.Python.Common (compile)

-- | Type énumérant les langages supportés par l'interpréteur
data Language = Python deriving Show

-- | Affiche le menu principal et retourne le langage choisi par l'utilisateur
showMenu :: IO Language
showMenu = do
    putStrLn "\nGlados Language Interpreter"
    putStrLn "=========================="
    putStrLn "1. Python"
    putStrLn "2. Exit"
    putStr "Choose a language (1-2): "
    hFlush stdout
    choice <- getLine
    case choice of
        "1" -> return Python
        "2" -> exitSuccess
        _ -> do
            putStrLn "Invalid choice. Please try again."
            showMenu

-- | Affiche et gère le menu spécifique à un langage donné
languageMenu :: Language -> IO ()
languageMenu lang = do
    putStrLn $ "\n" <> show lang <> " Interpreter"
    putStrLn "=================="
    putStrLn "1. Interactive mode"
    putStrLn "2. Load file"
    putStrLn "3. Back to main menu"
    putStr "Choose an option (1-3): "
    hFlush stdout
    choice <- getLine
    case (lang, choice) of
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

-- | Boucle infinie gérant l'affichage des menus
menuLoop :: IO ()
menuLoop = forever $ do
    lang <- showMenu
    languageMenu lang

-- | Gère les arguments passés en ligne de commande pour lancer l'interpréteur
-- | dans différents modes (REPL, exécution de fichier, compilation)
handleArgs :: [String] -> IO ()
handleArgs args = case args of
    ["-python"] -> Python.runRepl
    ["-python", file] -> do
        contents <- readFile file
        Python.runFile file contents
    ["-compile", file] -> do
        contents <- readFile file
        case parsePython contents of
            Left err -> putStrLn $ "Parse error: " <> show err
            Right exprs -> do
                let instructions = concatMap compile exprs
                putStrLn "Compiled Instructions:"
                mapM_ print instructions
                putStrLn "\nExecuting VM:"
                result <- executeVM instructions
                print result
    _ -> do
        putStrLn "Usage: glados-interpreter [-python|-compile] [file]"
        putStrLn "  -python       Use Python interpreter"
        putStrLn "  -compile      Compile Python file"
        putStrLn "  [file]        Optional input file"
        putStrLn "  No args       Launch interactive menu"
        putStrLn "\nExamples:"
        putStrLn "  glados-interpreter -python file.py"
        putStrLn "  cat file.py | glados-interpreter -python"
        putStrLn "  glados-interpreter -compile file.py"

-- | Point d'entrée principal du programme
-- | Configure la sortie sans buffer et lance soit le menu interactif
-- | soit le traitement des arguments selon le cas
main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    args <- getArgs
    if null args
        then menuLoop
        else handleArgs args
