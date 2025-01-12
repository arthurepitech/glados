{-# LANGUAGE ImportQualifiedPost #-}
module Language.C.Interpreter
    ( runRepl
    , runFile
    , runFileContent
    ) where

import Control.Monad (foldM, when)
import Control.Monad.IO.Class (liftIO)
import System.IO
import qualified System.Console.Haskeline as H
import Data.List (isPrefixOf)
import System.Directory (doesFileExist)
import System.FilePath (takeDirectory)
import qualified Data.Map as Map

import Language.C.Types
import Language.C.Parser
import Language.C.Evaluator
import qualified Language.C.Include as Inc

-- Évalue une expression et affiche le résultat
evalAndPrint :: Bool -> CEnv -> CExpr -> IO CEnv
evalAndPrint showPrompt env expr = do
    result <- evalCExpr expr env
    case result of
        Left err -> do
            when showPrompt $ putStrLn $ "Error: " ++ err
            return env
        Right (val, newEnv) -> do
            case val of
                CVVoid -> return ()
                _ -> when showPrompt $ print val
            return newEnv

-- Évalue une chaîne de caractères
evalString :: Bool -> CEnv -> FilePath -> String -> IO CEnv
evalString showPrompt env path input = do
    case parseC input of
        Left err -> do
            when showPrompt $ putStrLn $ "Parse error: " ++ show err
            return env
        Right exprs -> do
            -- Traite d'abord les includes
            env1 <- Inc.processIncludes path exprs env
            -- Évalue toutes les expressions
            env2 <- foldM (\e expr -> do
                result <- evalCExpr expr e
                case result of
                    Left err -> do
                        when showPrompt $ putStrLn $ "Error: " ++ err
                        return e
                    Right (_, newEnv) -> return newEnv
                ) env1 exprs
            -- Exécute main si présent
            case Map.lookup "main" env2 of
                Just (CVFunction _ body closure) -> do
                    result <- evalCExpr body closure
                    case result of
                        Left err -> do
                            when showPrompt $ putStrLn $ "Error: " ++ err
                            return env2
                        Right (_, newEnv) -> do
                            hFlush stdout
                            return newEnv
                _ -> return env2

-- Exécute un fichier
runFile :: FilePath -> IO ()
runFile path = do
    exists <- doesFileExist path
    if exists
        then do
            content <- readFile path
            env <- initCEnv
            _ <- evalString False env path content
            hFlush stdout
            return ()
        else putStrLn $ "Error: File not found: " ++ path

-- Traite le contenu d'un fichier
runFileContent :: String -> IO ()
runFileContent content = do
    env <- initCEnv
    _ <- evalString False env "repl" content
    hFlush stdout
    return ()

-- REPL
runRepl :: IO ()
runRepl = do
    putStrLn "C Interpreter"
    putStrLn "Type 'exit' to quit"
    env <- initCEnv
    let settings = H.Settings
            { H.complete = completeFunc
            , H.historyFile = Just ".c_history"
            , H.autoAddHistory = True
            }
    H.runInputT settings (replLoop env)
  where
    replLoop :: CEnv -> H.InputT IO ()
    replLoop env = do
        minput <- H.getInputLine "C> "
        case minput of
            Nothing -> return ()
            Just "exit" -> return ()
            Just input -> do
                newEnv <- liftIO $ evalString True env "repl" input
                replLoop newEnv

    completeFunc = H.completeWord Nothing " \t" $ \word ->
        return $ map H.simpleCompletion $ filter (isPrefixOf word) keywords

    keywords = [ "if", "else", "while", "for", "return", "int", "void"
               , "#include", "printf", "scanf", "strlen", "atoi" ] 