module Language.C.Interpreter
    ( runRepl
    , runFile
    ) where

import Control.Monad.IO.Class (liftIO)
import System.IO
import qualified System.Console.Haskeline as H
import Data.List (isPrefixOf)
import System.Directory (doesFileExist)
import System.FilePath (takeDirectory, (</>))

import Language.C.Types
import Language.C.Parser
import Language.C.Evaluator
import Language.C.Include

-- Évalue une expression et affiche le résultat
evalAndPrint :: CEnv -> CExpr -> IO CEnv
evalAndPrint env expr = do
    result <- evalCExpr expr env
    case result of
        Left err -> print err >> return env
        Right (val, newEnv) -> do
            print val
            return newEnv

-- Évalue une chaîne de caractères
evalString :: CEnv -> FilePath -> String -> IO CEnv
evalString env path input = do
    case parseC input of
        Left err -> print err >> return env
        Right exprs -> do
            newEnv <- processIncludes path exprs env
            foldl (\envIO expr -> envIO >>= \e -> evalAndPrint e expr) 
                  (return newEnv) 
                  exprs

-- Traite les includes
processIncludes :: FilePath -> [CExpr] -> CEnv -> IO CEnv
processIncludes currentPath exprs env = do
    let dir = takeDirectory currentPath
    foldl (processInclude dir) (return env) exprs
  where
    processInclude :: FilePath -> IO CEnv -> CExpr -> IO CEnv
    processInclude dir envIO (CInclude path) = do
        env <- envIO
        let fullPath = dir </> path
        exists <- doesFileExist fullPath
        if exists
            then do
                content <- readFile fullPath
                case parseC content of
                    Left err -> print err >> return env
                    Right includedExprs -> 
                        processIncludes fullPath includedExprs env
            else do
                putStrLn $ "Warning: Include file not found: " ++ fullPath
                return env
    processInclude _ envIO _ = envIO

-- Exécute un fichier
runFile :: FilePath -> IO ()
runFile path = do
    exists <- doesFileExist path
    if exists
        then do
            content <- readFile path
            env <- initCEnv
            _ <- evalString env path content
            return ()
        else putStrLn $ "Error: File not found: " ++ path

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
                newEnv <- liftIO $ evalString env "repl" input
                replLoop newEnv

    completeFunc = H.completeWord Nothing " \t" $ \word ->
        return $ map H.simpleCompletion $ filter (isPrefixOf word) keywords

    keywords = ["if", "else", "while", "for", "return", "int", "void", "#include"] 