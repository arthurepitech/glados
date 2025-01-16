module Language.Python.Evaluator
    ( eval
    , evalPyExpr
    ) where

import Control.Monad.Reader
import Control.Monad.Except
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map as Map
import Language.Python.Types

eval :: PyExpr -> PyEval PyValue
eval (PyLit val) = return val
eval (PyVar name) = do
    env <- ask
    case Map.lookup name env of
        Just val -> return val
        Nothing -> throwError $ "Variable '" ++ name ++ "' is not defined"
eval (PyFuncCall "print" args) = do
    vals <- mapM eval args
    liftIO $ do
        mapM_ (\val -> putStr (show val)) vals
        putStrLn ""
    return PyNone
eval (PyFuncCall name _) = do
    env <- ask
    case Map.lookup name env of
        Just (PyPrimFunc _) -> throwError $ "Function '" ++ name ++ "' not implemented yet"
        Just _ -> throwError $ "'" ++ name ++ "' is not callable"
        Nothing -> throwError $ "Function '" ++ name ++ "' is not defined"
eval _ = throwError "Not implemented yet"

evalPyExpr :: PyExpr -> PyEnv -> IO (Either String PyValue)
evalPyExpr expr env = runExceptT $ runReaderT (eval expr) env 