module Language.Python.Interpreter
    ( runRepl
    , runFile
    , runFileContent
    ) where

import Control.Monad.Reader
import Control.Monad.Except
import qualified System.Console.Haskeline as H
import Data.List (isPrefixOf)
import qualified Data.Map as Map

import Language.Python.Types
import Language.Python.Parser
import Language.Python.Evaluator

initEnv :: IO PyEnv
initEnv = return $ Map.fromList
    [ ("print", PyPrimFunc "print")
    , ("len", PyPrimFunc "len")
    , ("range", PyPrimFunc "range")
    ]

evalString :: PyEnv -> String -> IO ()
evalString env input = 
    case parsePython input of
        Left err -> putStrLn $ "Parse error: " ++ show err
        Right exprs -> do
            mapM_ (\expr -> do
                result <- evalPyExpr expr env
                case result of
                    Left err -> putStrLn $ "Error: " ++ err
                    Right _ -> return ()
                ) exprs

evalAndPrint :: PyEnv -> PyExpr -> IO ()
evalAndPrint env expr = do
    result <- evalPyExpr expr env
    case result of
        Left err -> putStrLn $ "Error: " ++ err
        Right PyNone -> return ()  -- Ne rien afficher pour None
        Right val -> print val

runFileContent :: String -> IO ()
runFileContent content = do
    env <- initEnv
    evalString env content

runFile :: FilePath -> String -> IO ()
runFile _ content = runFileContent content

runRepl :: IO ()
runRepl = do
    putStrLn "Python Interpreter"
    putStrLn "Type 'exit()' to quit"
    env <- initEnv
    let settings = H.Settings
            { H.complete = completeFunc
            , H.historyFile = Just ".python_history"
            , H.autoAddHistory = True
            }
    H.runInputT settings (replLoop env)
  where
    replLoop :: PyEnv -> H.InputT IO ()
    replLoop env = do
        minput <- H.getInputLine ">>> "
        case minput of
            Nothing -> return ()
            Just "exit()" -> return ()
            Just input -> do
                liftIO $ evalString env input
                replLoop env

    completeFunc = H.completeWord Nothing " \t" $ \word ->
        return $ map H.simpleCompletion $ filter (isPrefixOf word) keywords
    
    keywords = ["def", "if", "else", "while", "for", "in", "return", "True", "False", "None"]
