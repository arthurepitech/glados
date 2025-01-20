{-# LANGUAGE FlexibleContexts #-}  -- Nécessaire pour ReaderT/ExceptT stack
module Language.Lisp.Evaluator
    ( eval
    , getVar
    , defineVar
    , bindVars
    ) where

import Control.Monad.Reader
import Control.Monad.Except
import qualified Data.Map as Map
import Data.IORef

import Language.Lisp.Types
import Language.Lisp.Primitives

-- Fonctions d'aide pour l'environnement
getVar :: String -> LispEval LispVal
getVar var = do
    env <- ask
    result <- liftIO $ lookupVar env var
    maybe (throwError $ UnboundVar var) return result

defineVar :: String -> LispVal -> LispEval LispVal
defineVar var value = do
    env <- ask
    liftIO $ do
        valueRef <- readIORef env
        writeIORef env $ Map.insert var value valueRef
    return value

bindVars :: LispEnv -> [(String, LispVal)] -> IO LispEnv
bindVars envRef bindings = do
    env <- readIORef envRef
    newIORef $ Map.union (Map.fromList bindings) env

lookupVar :: LispEnv -> String -> IO (Maybe LispVal)
lookupVar envRef var = Map.lookup var <$> readIORef envRef

-- Évaluateur principal
eval :: LispVal -> LispEval LispVal
eval val@(LString _) = return val
eval val@(LNumber _) = return val
eval val@(LBool _) = return val
eval (LAtom id) = getVar id
eval (LList [LAtom "quote", val]) = return val
eval (LList [LAtom "if", pred, conseq, alt]) = do
    result <- eval pred
    case result of
        LBool False -> eval alt
        _ -> eval conseq
eval (LList [LAtom "define", LAtom var, form]) = do
    value <- eval form
    defineVar var value
eval (LList [LAtom "lambda", LList params, body]) = do
    env <- ask
    return $ LFunc { params = fmap show params
                  , body = body
                  , closure = env }
eval (LList (LAtom "lambda" : _)) = 
    throwError $ BadSpecialForm "Malformed lambda expression" (LList [])
eval (LList (function : args)) = do
    func <- eval function
    argVals <- mapM eval args
    apply func argVals
eval badForm = throwError $ BadSpecialForm "Unrecognized special form" badForm

apply :: LispVal -> [LispVal] -> LispEval LispVal
apply (LPrimFunc name) args = do
    env <- ask
    maybe (throwError $ NotFunction "Unrecognized primitive function" name)
          ($ args)
          (lookup name primitives)
apply (LFunc params body closure) args =
    if num params /= num args
    then throwError $ NumArgs (num params) args
    else do
        env <- liftIO . bindVars closure $ zip params args
        local (const env) (eval body)
    where num = toInteger . length
apply notFunc _ = throwError $ NotFunction "Not a function" (show notFunc)