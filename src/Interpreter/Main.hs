module Interpreter.Main where

import System.Environment (getArgs)
import System.IO
import System.Exit (exitSuccess)
import Control.Monad (forever, void, when)
import qualified Language.Python.Interpreter as Python
import qualified Language.Lisp.Interpreter as Lisp
import qualified Data.Map as Map

import Language.Python.Types
import Language.Python.Parser (parsePython)
import Language.Python.VM.Types
import Language.Python.VM.Executor (executeVM)
import Language.Python.Common (compile)

-- | Type énumérant les langages supportés par l'interpréteur
data Language = Python | Lisp deriving (Show, Eq)

-- | Affiche le menu principal et retourne le langage choisi par l'utilisateur
showMenu :: IO Language
showMenu = do
    putStrLn "\nGlados Language Interpreter"
    putStrLn "=========================="
    putStrLn "1. Python"
    putStrLn "2. Lisp"
    putStrLn "3. Exit"
    putStr "Choose a language (1-3): "
    hFlush stdout
    choice <- getLine
    case choice of
        "1" -> return Python
        "2" -> return Lisp
        "3" -> exitSuccess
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
        (Lisp, "1") -> Lisp.runRepl
        (Lisp, "2") -> do
            putStr "Enter file path: "
            hFlush stdout
            file <- getLine
            content <- readFile file
            Lisp.runFile file content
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
handleArgs ["-h"] = showHelp
handleArgs ["--help"] = showHelp
handleArgs ["-v"] = showVersion
handleArgs ["--version"] = showVersion
handleArgs ["-p", file] = do
    content <- readFile file
    Python.runFile file content
handleArgs ["-l", file] = do
    content <- readFile file
    Lisp.runFile file content
handleArgs [file] = do
    content <- readFile file
    case getLanguageFromExt file of
        Python -> Python.runFile file content
        Lisp -> Lisp.runFile file content
handleArgs [] = menuLoop  -- Ajout du cas sans arguments
handleArgs _ = showHelp

-- | Détermine le langage en fonction de l'extension du fichier
getLanguageFromExt :: String -> Language
getLanguageFromExt file
    | ext == ".py" = Python
    | ext == ".lisp" || ext == ".lsp" = Lisp
    | otherwise = Python  -- Python par défaut
    where ext = reverse . takeWhile (/= '.') . reverse $ file

-- | Affiche l'aide
showHelp :: IO ()
showHelp = do
    putStrLn "Glados Interpreter v0.1.0"
    putStrLn "Usage:"
    putStrLn "  glados-interpreter                  Start interactive menu"
    putStrLn "  glados-interpreter -p <file.py>     Run Python file"
    putStrLn "  glados-interpreter -l <file.scm>    Run Lisp file"
    putStrLn "  glados-interpreter <file>           Run file (auto-detect language)"
    putStrLn ""
    putStrLn "Options:"
    putStrLn "  -h, --help     Show this help message"
    putStrLn "  -v, --version  Show version"
    putStrLn ""
    putStrLn "Supported file extensions:"
    putStrLn "  .py            Python source files"
    putStrLn "  .lisp, .scm    Lisp source files"

-- | Affiche la version
showVersion :: IO ()
showVersion = putStrLn "Glados Interpreter v0.1.0"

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
