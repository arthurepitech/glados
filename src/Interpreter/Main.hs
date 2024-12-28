module Interpreter.Main (main) where

import Common.Environment.Types (defineVar, lookupVar)
import Common.Types
import Control.Monad.Except
import Control.Monad.Reader
import Data.List (isPrefixOf)
import Interpreter.Environment  (initializeEnv)
import Interpreter.Evaluator    (eval)
import Interpreter.Parser       (parseExpr, parseProgram, sexprToExpr)
import System.Exit
import System.IO
import System.Console.Haskeline

handleError :: TypeError -> String
handleError (TypeMismatch expected got) =
    "Type error: expected " ++ expected ++ " but got " ++ got
handleError (UnboundVariable var) =
    "Unbound variable: " ++ var
handleError (InvalidArguments msg) =
    "Error: " ++ msg
handleError DivisionByZero =
    "Error: division by zero"
handleError EmptyList =
    "Error: empty list"
handleError (NotAFunction t) =
    "Error: expected function but got " ++ t
handleError (InvalidExpression msg) =
    "Invalid expression: " ++ msg
handleError (Default msg) =
    "Error: " ++ msg

-- Fonction pour évaluer une seule ligne
evalLine :: EvalContext -> String -> IO ()
evalLine ctx line = do
    case parseExpr line of
        Left err -> hPutStrLn stderr $ "Syntax error: " ++ show err
        Right sexpr -> 
            case sexprToExpr sexpr of
                Left err -> hPutStrLn stderr $ "Conversion error: " ++ err
                Right expr -> do
                    result <- runExceptT $ runReaderT (eval expr) ctx
                    case result of
                        Left err -> hPutStrLn stderr $ handleError err
                        Right val -> print val

-- Fonction pour évaluer un programme complet
evalProgram :: EvalContext -> String -> IO ()
evalProgram ctx input = do
    case parseProgram input of
        Left err -> do
            hPutStrLn stderr $ "Syntax error: " ++ show err
            exitWith (ExitFailure 84)
        Right sexprs ->
            case mapM sexprToExpr sexprs of
                Left err -> do
                    hPutStrLn stderr $ "Conversion error: " ++ err
                    exitWith (ExitFailure 84)
                Right exprs -> forM_ exprs $ \expr -> do
                    result <- runExceptT $ runReaderT (eval expr) ctx
                    case result of
                        Left err -> hPutStrLn stderr $ handleError err
                        Right val -> print val

-- REPL avec historique et auto-complétion
repl :: EvalContext -> InputT IO ()
repl ctx = do
    minput <- getInputLine "glados> "
    case minput of
        Nothing -> outputStrLn "\nGoodbye!"  -- Ctrl-D
        Just input -> case input of
            ":q" -> outputStrLn "Goodbye!"
            ":quit" -> outputStrLn "Goodbye!"
            ":exit" -> outputStrLn "Goodbye!"
            _ -> do
                when (not $ null input) $ liftIO $ evalLine ctx input
                repl ctx

-- Liste des mots-clés et fonctions disponibles
completions :: [String]
completions = 
    -- Fonctions primitives
    [ "car", "cdr", "cons", "list", "append", "length"
    , "null?", "list?", "symbol?", "fact", "map"
    , "make-list", "set-car!"
    -- Opérateurs
    , "+", "-", "*", "div", "mod", "!="
    , "eq?", "<", ">", "<=", ">="
    -- Booléens
    , "not", "and", "or"
    -- Chaînes
    , "string-append", "string-length"
    -- Mots-clés
    , "define", "lambda", "if", "quote"
    ]

-- Fonction d'auto-complétion améliorée
completeFunc :: CompletionFunc IO
completeFunc = completeWord Nothing " \t()" findCompletion
  where
    findCompletion :: String -> IO [Completion]
    findCompletion str = do
        let matches = filter (str `isPrefixOf`) completions
        return $ map mkCompletion matches
    
    mkCompletion :: String -> Completion
    mkCompletion str = Completion 
        { replacement = str
        , display = str
        , isFinished = False
        }

-- Configuration de Haskeline
settings :: Settings IO
settings = Settings
    { complete = completeFunc
    , historyFile = Just ".glados_history"
    , autoAddHistory = True
    }

-- Fonction principale
main :: IO ()
main = do
    env <- initializeEnv eval
    let ctx = EvalContext env 0
    
    -- Vérifie si l'entrée vient d'un pipe ou est interactive
    isPipe <- hIsTerminalDevice stdin
    if not isPipe
        then do
            -- Mode pipe : lit tout l'input
            input <- getContents
            evalProgram ctx input
        else do
            -- Mode interactif : lance le REPL avec historique
            putStrLn "Welcome to Glados REPL!"
            putStrLn "Type :q, :quit, or :exit to quit"
            runInputT settings $ repl ctx
