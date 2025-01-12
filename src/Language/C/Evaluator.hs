module Language.C.Evaluator
    ( evalCExpr
    , initCEnv
    ) where

import Control.Monad.State
import qualified Data.Map as Map
import Language.C.Types

-- Évalue une expression C
evalCExpr :: CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalCExpr expr env = case expr of
    CInclude _ -> return $ Right (CVoid, env)  -- Skip includes during evaluation
    CInt n -> return $ Right (CInt n, env)
    CVar name -> case Map.lookup name env of
        Just val -> return $ Right (val, env)
        Nothing -> return $ Left $ "Undefined variable: " ++ name
    CAssign name expr' -> do
        result <- evalCExpr expr' env
        case result of
            Left err -> return $ Left err
            Right (val, _) -> return $ Right (val, Map.insert name val env)
    CBlock exprs -> foldM evalBlock (CVoid, env) exprs
    CIf cond conseq alt -> evalIf cond conseq alt env
    CWhile cond body -> evalWhile cond body env
    CFor init_ cond step body -> evalFor init_ cond step body env
    CBinOp op left right -> evalBinOp op left right env
    CUnaryOp op expr' -> evalUnaryOp op expr' env

-- Évalue un bloc d'expressions
evalBlock :: (CValue, CEnv) -> CExpr -> IO (Either String (CValue, CEnv))
evalBlock (_, env) expr = evalCExpr expr env

-- Évalue une condition if
evalIf :: CExpr -> CExpr -> CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalIf cond conseq alt env = do
    condResult <- evalCExpr cond env
    case condResult of
        Left err -> return $ Left err
        Right (CInt 0, _) -> evalCExpr alt env
        Right (_, _) -> evalCExpr conseq env

-- Évalue une boucle while
evalWhile :: CExpr -> CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalWhile cond body env = do
    condResult <- evalCExpr cond env
    case condResult of
        Left err -> return $ Left err
        Right (CInt 0, _) -> return $ Right (CVoid, env)
        Right (_, newEnv) -> do
            bodyResult <- evalCExpr body newEnv
            case bodyResult of
                Left err -> return $ Left err
                Right (_, finalEnv) -> evalWhile cond body finalEnv

-- Évalue une boucle for
evalFor :: CExpr -> CExpr -> CExpr -> CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalFor init_ cond step body env = do
    initResult <- evalCExpr init_ env
    case initResult of
        Left err -> return $ Left err
        Right (_, env1) -> evalForLoop cond step body env1
  where
    evalForLoop cond step body env = do
        condResult <- evalCExpr cond env
        case condResult of
            Left err -> return $ Left err
            Right (CInt 0, _) -> return $ Right (CVoid, env)
            Right (_, _) -> do
                bodyResult <- evalCExpr body env
                case bodyResult of
                    Left err -> return $ Left err
                    Right (_, env1) -> do
                        stepResult <- evalCExpr step env1
                        case stepResult of
                            Left err -> return $ Left err
                            Right (_, env2) -> evalForLoop cond step body env2

-- Évalue un opérateur binaire
evalBinOp :: String -> CExpr -> CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalBinOp op left right env = do
    leftResult <- evalCExpr left env
    case leftResult of
        Left err -> return $ Left err
        Right (leftVal, env1) -> do
            rightResult <- evalCExpr right env1
            case rightResult of
                Left err -> return $ Left err
                Right (rightVal, env2) -> 
                    return $ Right (applyBinOp op leftVal rightVal, env2)

-- Évalue un opérateur unaire
evalUnaryOp :: String -> CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalUnaryOp op expr env = do
    result <- evalCExpr expr env
    case result of
        Left err -> return $ Left err
        Right (val, newEnv) -> return $ Right (applyUnaryOp op val, newEnv)

-- Applique un opérateur binaire
applyBinOp :: String -> CValue -> CValue -> CValue
applyBinOp "+" (CInt a) (CInt b) = CInt (a + b)
applyBinOp "-" (CInt a) (CInt b) = CInt (a - b)
applyBinOp "*" (CInt a) (CInt b) = CInt (a * b)
applyBinOp "/" (CInt a) (CInt b) = CInt (a `div` b)
applyBinOp "%" (CInt a) (CInt b) = CInt (a `mod` b)
applyBinOp "<" (CInt a) (CInt b) = CInt (if a < b then 1 else 0)
applyBinOp ">" (CInt a) (CInt b) = CInt (if a > b then 1 else 0)
applyBinOp "<=" (CInt a) (CInt b) = CInt (if a <= b then 1 else 0)
applyBinOp ">=" (CInt a) (CInt b) = CInt (if a >= b then 1 else 0)
applyBinOp "==" (CInt a) (CInt b) = CInt (if a == b then 1 else 0)
applyBinOp "!=" (CInt a) (CInt b) = CInt (if a /= b then 1 else 0)
applyBinOp "&&" (CInt a) (CInt b) = CInt (if a /= 0 && b /= 0 then 1 else 0)
applyBinOp "||" (CInt a) (CInt b) = CInt (if a /= 0 || b /= 0 then 1 else 0)
applyBinOp _ _ _ = CVoid

-- Applique un opérateur unaire
applyUnaryOp :: String -> CValue -> CValue
applyUnaryOp "-" (CInt n) = CInt (-n)
applyUnaryOp "!" (CInt n) = CInt (if n == 0 then 1 else 0)
applyUnaryOp _ _ = CVoid

-- Initialise l'environnement
initCEnv :: IO CEnv
initCEnv = return Map.empty
