module Language.Python.Evaluator
    ( eval
    , evalPyExpr
    ) where

import Control.Monad.Reader
import Control.Monad.Except
import qualified Data.Map as Map
import Language.Python.Types
    ( PyValue(..)
    , PyExpr(..)
    , PyEnv
    , PyEval
    , mkPyFunction
    , toFloat
    )
import Control.Monad.IO.Class (liftIO)
{-# LANGUAGE LambdaCase #-}

-- | Évalue une expression Python et retourne sa valeur
eval :: PyExpr -> PyEval PyValue
eval (PyLit val) = return val
eval (PyVar name) = do
    env <- ask
    case Map.lookup name env of
        Just val -> return val
        Nothing -> throwError $ "Variable '" ++ name ++ "' is not defined"
eval (PyAssign varName expr) = do
    val <- eval expr
    env <- ask
    let newEnv = Map.insert varName val env
    local (const newEnv) (return val)
eval (PyFuncDef funcName funcParams funcBody) = do
    env <- ask
    let func = mkPyFunction funcParams funcBody env
    let newEnv = Map.insert funcName func env
    local (const newEnv) (return PyNone)
eval (PyBinOp op left right) = do
    lval <- eval left
    rval <- eval right
    case (op, lval, rval) of
        -- Opérations arithmétiques sur les entiers et flottants
        ("+", PyInt n1, PyInt n2) -> return $ PyInt (n1 + n2)
        ("+", PyFloat f1, PyFloat f2) -> return $ PyFloat (f1 + f2)
        ("+", PyInt n1, PyFloat f2) -> return $ PyFloat (fromIntegral n1 + f2)
        ("+", PyFloat f1, PyInt n2) -> return $ PyFloat (f1 + fromIntegral n2)
        
        -- Concaténation de chaînes et listes
        ("+", PyString s1, PyString s2) -> return $ PyString (s1 ++ s2)
        ("+", PyList l1, PyList l2) -> return $ PyList (l1 ++ l2)
        
        -- Soustraction
        ("-", PyInt n1, PyInt n2) -> return $ PyInt (n1 - n2)
        ("-", PyFloat f1, PyFloat f2) -> return $ PyFloat (f1 - f2)
        
        -- Multiplication
        ("*", PyInt n1, PyInt n2) -> return $ PyInt (n1 * n2)
        ("*", PyFloat f1, PyFloat f2) -> return $ PyFloat (f1 * f2)
        ("*", PyInt n1, PyFloat f2) -> return $ PyFloat (fromIntegral n1 * f2)
        ("*", PyFloat f1, PyInt n2) -> return $ PyFloat (f1 * fromIntegral n2)
        ("*", PyString s, PyInt n) -> return $ PyString (concat $ replicate (fromInteger n) s)
        ("*", PyList l, PyInt n) -> return $ PyList (concat $ replicate (fromInteger n) l)
        
        -- Division avec vérification division par zéro
        ("/", _, _) -> do
            let f1 = toFloat lval
            let f2 = toFloat rval
            if f2 == 0
                then throwError "Division by zero"
                else return $ PyFloat (f1 / f2)
        ("+", PyList l1, PyList l2) -> return $ PyList (l1 ++ l2)
        ("*", PyList l, PyInt n) -> return $ PyList (concat $ replicate (fromInteger n) l)
        ("/", PyInt n1, PyInt n2) 
            | n2 == 0 -> throwError "Division by zero"
            | otherwise -> return $ PyFloat (fromIntegral n1 / fromIntegral n2)
        ("/", PyFloat f1, PyFloat f2)
            | f2 == 0 -> throwError "Division by zero"
            | otherwise -> return $ PyFloat (f1 / f2)
            
        -- Opérateurs de comparaison
        ("==", _, _) -> return $ PyBool (lval == rval)
        ("!=", _, _) -> return $ PyBool (lval /= rval)
        ("<", PyInt n1, PyInt n2) -> return $ PyBool (n1 < n2)
        ("<", PyFloat f1, PyFloat f2) -> return $ PyBool (f1 < f2)
        (">", PyInt n1, PyInt n2) -> return $ PyBool (n1 > n2)
        (">", PyFloat f1, PyFloat f2) -> return $ PyBool (f1 > f2)
        ("<=", PyInt n1, PyInt n2) -> return $ PyBool (n1 <= n2)
        ("<=", PyFloat f1, PyFloat f2) -> return $ PyBool (f1 <= f2)
        (">=", PyInt n1, PyInt n2) -> return $ PyBool (n1 >= n2)
        (">=", PyFloat f1, PyFloat f2) -> return $ PyBool (f1 >= f2)
        _ -> throwError $ "Unsupported operand types for " ++ op

-- | Évalue un appel de fonction
eval (PyFuncCall funcName args) = do
    env <- ask
    case Map.lookup funcName env of
        Just (PyFunction funcParams funcBody funcClosure) -> do
            if length funcParams /= length args
                then throwError $ "Function '" ++ funcName ++ "' expects "
                               ++ show (length funcParams) ++ " arguments"
                else do
                    argVals <- mapM eval args
                    let funcEnv = foldr (\(p, v) acc -> Map.insert p v acc) funcClosure (zip funcParams argVals)
                    result <- local (const funcEnv) (eval funcBody)
                    case result of
                        PyNone -> return PyNone
                        _ -> return result
        -- Fonction primitive print
        Just (PyPrimFunc "print") -> do
            vals <- mapM eval args
            liftIO $ do
                mapM_ (\val -> putStr (show val ++ " ")) vals
                putStrLn ""
            return PyNone
        Just (PyPrimFunc _) -> throwError $ "Function '" ++ funcName ++ "' not implemented yet"
        Just _ -> throwError $ "'" ++ funcName ++ "' is not callable"
        Nothing -> throwError $ "Function '" ++ funcName ++ "' is not defined"

-- | Évalue un bloc d'expressions
eval (PyBlock exprs) = do
    env <- ask
    foldM (\_ expr -> do
        val <- local (const env) (eval expr)
        case val of
            returnVal@(PyReturnValue _) -> return returnVal
            _ -> return val
        ) PyNone exprs

-- | Évalue une instruction return
eval (PyReturn expr) = do
    val <- eval expr
    return $ PyReturnValue val

-- | Évalue un opérateur unaire
eval (PyUnaryOp "-" expr) = do
    val <- eval expr
    case val of
        PyInt n -> return $ PyInt (-n)
        PyFloat f -> return $ PyFloat (-f)
        _ -> throwError "Unsupported operand type for unary -"

-- | Évalue une f-string
eval (PyFString _ parts) = do
    evaluatedParts <- mapM eval parts
    let stringParts = map showPyValue evaluatedParts
    return $ PyString $ concat stringParts
  where
    showPyValue (PyString s) = s
    showPyValue val = show val

-- | Évalue une opération de puissance
eval (PyPower base exponent) = do
    baseVal <- eval base
    expVal <- eval exponent
    case (baseVal, expVal) of
        (PyInt b, PyInt e) -> return $ PyInt (b ^ e)
        (PyFloat b, PyInt e) -> return $ PyFloat (b ^^ e)
        (PyInt b, PyFloat e) -> return $ PyFloat (fromIntegral b ** e)
        (PyFloat b, PyFloat e) -> return $ PyFloat (b ** e)
        _ -> throwError "Unsupported operand types for **"
eval _ = throwError "Not implemented yet"

-- | Évalue une expression Python dans un environnement donné
evalPyExpr :: PyExpr -> PyEnv -> IO (Either String PyValue)
evalPyExpr expr env = runExceptT $ runReaderT (eval expr) env