module Language.C.Evaluator
    ( evalCExpr
    , initCEnv
    ) where

import Control.Monad
import qualified Data.Map as Map
import Language.C.Types
import Language.C.Primitives

-- Évalue une expression C
evalCExpr :: CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalCExpr expr env = case expr of
    CInclude _ -> return $ Right (CVVoid, env)
    CLit lit -> return $ Right (evalLiteral lit, env)
    CVar name -> case Map.lookup name env of
        Just val -> return $ Right (val, env)
        Nothing -> return $ Left $ "Undefined variable: " ++ name
    CAssign name expr' -> do
        result <- evalCExpr expr' env
        case result of
            Left err -> return $ Left err
            Right (val, _) -> return $ Right (val, Map.insert name val env)
    CBinary op left right -> do
        leftResult <- evalCExpr left env
        case leftResult of
            Left err -> return $ Left err
            Right (leftVal, env1) -> do
                rightResult <- evalCExpr right env1
                case rightResult of
                    Left err -> return $ Left err
                    Right (rightVal, env2) -> 
                        return $ Right (evalBinaryOp op leftVal rightVal, env2)
    CUnary op expr' -> do
        result <- evalCExpr expr' env
        case result of
            Left err -> return $ Left err
            Right (val, newEnv) -> return $ Right (evalUnaryOp op val, newEnv)
    CFuncCall "main" _ -> do
        case Map.lookup "main" env of
            Just (CVFunction _ body closure) -> do
                result <- evalCExpr body closure
                case result of
                    Left err -> return $ Left err
                    Right (val, _) -> return $ Right (val, env)
            Just _ -> return $ Left "main n'est pas une fonction"
            Nothing -> return $ Left "main: fonction non trouvée"
    CFuncCall name args -> do
        argResults <- mapM (`evalCExpr` env) args
        case collectResults argResults of
            Left err -> return $ Left err
            Right argVals -> case Map.lookup name env of
                Just (CVFunction params body closure) -> do
                    if length params /= length argVals
                        then return $ Left $ "Nombre incorrect d'arguments pour " ++ name
                        else do
                            let newEnv = foldr (\((_, pname), val) acc -> Map.insert pname val acc) 
                                             closure 
                                             (zip params argVals)
                            evalCExpr body newEnv
                Just (CVPrimitive f) -> do
                    result <- f argVals
                    case result of
                        Left err -> return $ Left err
                        Right val -> return $ Right (val, env)
                _ -> return $ Left $ "La valeur " ++ name ++ " n'est pas une fonction"
                Nothing -> return $ Left $ "Fonction inconnue: " ++ name
    CBlock exprs -> evalBlock exprs env
    CIf cond conseq alt -> evalIf cond conseq alt env
    CWhile cond body -> evalWhile cond body env
    CFor init_ cond step body -> evalFor init_ cond step body env
    CFuncDef _ name params body -> do
        let func = CVFunction params body env
        return $ Right (func, Map.insert name func env)
    CReturn retExpr -> evalCExpr retExpr env

-- Helper pour collecter les résultats des évaluations d'arguments
collectResults :: [Either String (CValue, CEnv)] -> Either String [CValue]
collectResults results = case sequence results of
    Left err -> Left err
    Right vals -> Right (map fst vals)

-- Évalue un littéral
evalLiteral :: CLiteral -> CValue
evalLiteral (CLInt n) = CVInt n
evalLiteral (CLChar c) = CVChar c
evalLiteral (CLString s) = CVString s

-- Évalue un bloc d'expressions
evalBlock :: [CExpr] -> CEnv -> IO (Either String (CValue, CEnv))
evalBlock [] env = return $ Right (CVVoid, env)
evalBlock (expr:exprs) env = do
    result <- evalCExpr expr env
    case result of
        Left err -> return $ Left err
        Right (_, newEnv) -> evalBlock exprs newEnv

-- Évalue une condition if
evalIf :: CExpr -> CExpr -> CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalIf cond conseq alt env = do
    condResult <- evalCExpr cond env
    case condResult of
        Left err -> return $ Left err
        Right (CVInt 0, _) -> evalCExpr alt env
        Right (_, _) -> evalCExpr conseq env

-- Évalue une boucle while
evalWhile :: CExpr -> CExpr -> CEnv -> IO (Either String (CValue, CEnv))
evalWhile cond body env = do
    condResult <- evalCExpr cond env
    case condResult of
        Left err -> return $ Left err
        Right (CVInt 0, _) -> return $ Right (CVVoid, env)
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
        Right (_, env1) -> evalForLoop env1
  where
    evalForLoop env = do
        condResult <- evalCExpr cond env
        case condResult of
            Left err -> return $ Left err
            Right (CVInt 0, _) -> return $ Right (CVVoid, env)
            Right (_, _) -> do
                bodyResult <- evalCExpr body env
                case bodyResult of
                    Left err -> return $ Left err
                    Right (_, env1) -> do
                        stepResult <- evalCExpr step env1
                        case stepResult of
                            Left err -> return $ Left err
                            Right (_, env2) -> evalForLoop env2

-- Évalue un opérateur binaire
evalBinaryOp :: COperator -> CValue -> CValue -> CValue
evalBinaryOp op (CVInt a) (CVInt b) = case op of
    CAdd -> CVInt $ a + b
    CSub -> CVInt $ a - b
    CMul -> CVInt $ a * b
    CDiv -> CVInt $ a `div` b
    CMod -> CVInt $ a `mod` b
    CEq  -> CVInt $ if a == b then 1 else 0
    CNeq -> CVInt $ if a /= b then 1 else 0
    CLt  -> CVInt $ if a < b  then 1 else 0
    CGt  -> CVInt $ if a > b  then 1 else 0
    CLte -> CVInt $ if a <= b then 1 else 0
    CGte -> CVInt $ if a >= b then 1 else 0
    CAnd -> CVInt $ if a /= 0 && b /= 0 then 1 else 0
    COr  -> CVInt $ if a /= 0 || b /= 0 then 1 else 0
    CNot -> CVInt $ if a /= 0 then 0 else 1
evalBinaryOp _ _ _ = CVVoid

-- Évalue un opérateur unaire
evalUnaryOp :: COperator -> CValue -> CValue
evalUnaryOp CSub (CVInt n) = CVInt (-n)
evalUnaryOp CNot (CVInt n) = CVInt (if n == 0 then 1 else 0)
evalUnaryOp _ _ = CVVoid

-- Initialise l'environnement
initCEnv :: IO CEnv
initCEnv = return initPrimitives
