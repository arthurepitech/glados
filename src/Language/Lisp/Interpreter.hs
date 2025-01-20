module Language.Lisp.Interpreter
    ( runRepl
    , runFile
    , runFileContent
    ) where

import qualified System.Console.Haskeline as H
import Control.Monad.Reader
import Control.Monad.Except
import Data.List (isPrefixOf)
import Data.Char (isSpace)
import Data.IORef
import qualified Data.Map as Map

import Language.Lisp.Types
import Language.Lisp.Parser
import Language.Lisp.Evaluator
import Language.Lisp.Primitives

-- Initialise l'environnement avec les primitives
initEnv :: IO LispEnv
initEnv = do
    env <- newIORef Map.empty
    mapM_ (uncurry (defineInitial env)) primitiveFunctions
    return env
  where
    defineInitial envRef var val = do
        env <- readIORef envRef
        writeIORef envRef $ Map.insert var val env
        return ()

-- Évalue une expression et affiche le résultat
evalAndPrint :: LispEnv -> LispVal -> IO ()
evalAndPrint env expr = do
    result <- runExceptT (runReaderT (eval expr) env)
    case result of
        Left err -> print err
        Right val -> print val

-- Évalue une chaîne de caractères
evalString :: LispEnv -> String -> IO ()
evalString env input = 
    case parseLisp input of
        Left err -> print . ParseError $ show err
        Right exprs -> mapM_ (evalAndPrint env) exprs

-- Traite le contenu d'un fichier
runFileContent :: String -> IO ()
runFileContent content = do
    env <- initEnv
    evalString env content

-- Modifié pour utiliser runFileContent
runFile :: FilePath -> String -> IO ()
runFile "-" content = runFileContent content
runFile path _ = do
    content <- readFile path
    runFileContent content

-- REPL
runRepl :: IO ()
runRepl = do
    putStrLn "Lisp Interpreter"
    putStrLn "Type 'exit' to quit"
    env <- initEnv
    let completeFunc = H.completeWord Nothing " \t" $ \word ->
            return . fmap H.simpleCompletion $ filter (isPrefixOf word) primitiveNames
        settings = H.Settings
            { H.complete = completeFunc
            , H.historyFile = Just ".lisp_history"
            , H.autoAddHistory = True
            }
    H.runInputT settings (replLoop env)
  where
    replLoop :: LispEnv -> H.InputT IO ()
    replLoop env = do
        minput <- H.getInputLine "Lisp> "
        case minput of
            Nothing -> return ()
            Just "exit" -> return ()
            Just input -> do
                liftIO $ evalString env input
                replLoop env

-- Liste des noms de primitives pour l'autocomplétion
primitiveNames :: [String]
primitiveNames = fmap fst primitives