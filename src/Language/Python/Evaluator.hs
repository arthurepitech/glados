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
eval (PyBinOp op left right) = do
    lval <- eval left
    rval <- eval right
    case (op, lval, rval) of
        ("+", PyString s1, PyString s2) -> return $ PyString (s1 ++ s2)
        ("+", PyInt n1, PyInt n2) -> return $ PyInt (n1 + n2)
        ("+", PyList l1, PyList l2) -> return $ PyList (l1 ++ l2)
        ("-", PyInt n1, PyInt n2) -> return $ PyInt (n1 - n2)
        ("*", PyInt n1, PyInt n2) -> return $ PyInt (n1 * n2)
        ("*", PyString s, PyInt n) -> return $ PyString (concat $ replicate (fromInteger n) s)
        ("*", PyList l, PyInt n) -> return $ PyList (concat $ replicate (fromInteger n) l)
        ("/", PyInt n1, PyInt n2) 
            | n2 == 0 -> throwError "Division by zero"
            | otherwise -> return $ PyInt (n1 `div` n2)
        _ -> throwError $ "Unsupported operand types for " ++ op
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