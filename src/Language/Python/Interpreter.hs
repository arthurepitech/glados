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
import Control.Monad.State
import Control.Monad.IO.Class (liftIO)

import Language.Python.Types
import Language.Python.Parser
import Language.Python.Evaluator

-- | État global de l'interpréteur contenant l'environnement d'exécution
data InterpreterState = InterpreterState
    { environment :: PyEnv
    }

type Interpreter a = StateT InterpreterState IO a

-- | Évalue une expression en maintenant l'état de l'interpréteur
-- | Gère les cas spéciaux comme les assignations et définitions de fonctions
evalWithState :: PyExpr -> Interpreter (Either String PyValue)
evalWithState expr = do
    state <- get
    case expr of
        PyAssign name valueExpr -> do
            valueResult <- liftIO $ evalPyExpr valueExpr (environment state)
            case valueResult of
                Right val -> do
                    modify $ \s -> s { environment = Map.insert name val (environment s) }
                    return $ Right val
                Left err -> return $ Left err
        
        PyFuncDef name params body -> do
            let func = mkPyFunction params body (environment state)
            modify $ \s -> s { environment = Map.insert name func (environment s) }
            return $ Right PyNone
        
        _ -> do
            result <- liftIO $ evalPyExpr expr (environment state)
            return result

-- | Évalue une séquence d'expressions et affiche les résultats appropriés
evalProgram :: [PyExpr] -> Interpreter ()
evalProgram exprs = do
    forM_ exprs $ \expr -> do
        result <- evalWithState expr
        case result of
            Left err -> liftIO $ putStrLn $ "Error: " ++ err
            Right val -> case expr of
                PyFuncCall name _ | name == "print" -> return ()
                PyFuncCall {} -> when (val /= PyNone) $ liftIO $ print val
                PyAssign {} -> return ()
                _ -> case val of
                    PyNone -> return ()
                    PyReturnValue v -> liftIO $ print v
                    _ -> liftIO $ print val

-- | Récupère la valeur d'une variable depuis l'environnement
getVariable :: String -> Interpreter (Maybe PyValue)
getVariable name = do
    state <- get
    return $ Map.lookup name (environment state)

-- | Définit ou met à jour une variable dans l'environnement
setVariable :: String -> PyValue -> Interpreter ()
setVariable name value = do
    modify $ \s -> s { environment = Map.insert name value (environment s) }

-- | Crée l'environnement initial avec les fonctions primitives Python
initEnv :: IO PyEnv
initEnv = return $ Map.fromList
    [ ("print", PyPrimFunc "print")
    , ("len", PyPrimFunc "len")
    , ("range", PyPrimFunc "range")
    , ("str", PyPrimFunc "str")
    , ("int", PyPrimFunc "int")
    , ("float", PyPrimFunc "float")
    , ("bool", PyPrimFunc "bool")
    , ("list", PyPrimFunc "list")
    ]

-- | Initialise l'état de l'interpréteur avec l'environnement par défaut
initState :: IO InterpreterState
initState = do
    env <- initEnv
    return $ InterpreterState env

-- | Exécute du code Python fourni sous forme de chaîne de caractères
runFileContent :: String -> IO ()
runFileContent content = do
    case parsePython content of
        Left err -> putStrLn $ "Parse error: " ++ show err
        Right exprs -> do
            initSt <- initState
            void $ runStateT (evalProgram exprs) initSt

-- | Exécute un fichier Python
runFile :: FilePath -> String -> IO ()
runFile _ content = runFileContent content

-- | Lance un REPL (Read-Eval-Print Loop) interactif pour Python
runRepl :: IO ()
runRepl = do
    putStrLn "Python Interpreter"
    putStrLn "Type 'exit()' to quit"
    initSt <- initState
    let settings = H.Settings
            { H.complete = completeFunc
            , H.historyFile = Just ".python_history"
            , H.autoAddHistory = True
            }
    H.runInputT settings (replLoop initSt)
  where
    replLoop :: InterpreterState -> H.InputT IO ()
    replLoop st = do
        minput <- H.getInputLine ">>> "
        case minput of
            Nothing -> return ()
            Just "exit()" -> return ()
            Just input -> do
                case parsePython input of
                    Left err -> liftIO $ putStrLn $ "Parse error: " ++ show err
                    Right exprs -> do
                        (_, newSt) <- liftIO $ runStateT (evalProgram exprs) st
                        replLoop newSt

    completeFunc = H.completeWord Nothing " \t" $ \word ->
        return $ map H.simpleCompletion $ filter (isPrefixOf word) keywords
    
    keywords = ["def", "if", "else", "while", "for", "in", "return", "True", "False", "None"]