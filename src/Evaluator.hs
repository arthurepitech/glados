module Evaluator (eval, evalProgram, runProgram) where

import           Builtins             (primitives)
import           Control.Monad.Except
import           Control.Monad.Reader
import           Data.IORef           (modifyIORef, newIORef, readIORef)
import qualified Data.Map             as Map
import           Environment
import           System.Exit
import           System.IO
import           Types

eval :: Expr -> Eval Value
eval (Quote expr) = evalQuote expr
eval (QuotedList exprs) = do
    vals <- mapM evalQuote exprs
    return $ ListVal vals
eval expr = case expr of
    List []                     -> return $ ListVal []
    List (Symbol "quote" : [x]) -> evalQuote x
    _                           -> eval' expr

eval' :: Expr -> Eval Value
eval' (Number n) = return $ IntVal n
eval' (Boolean b) = return $ BoolVal b
eval' (StringLiteral s) = return $ StringVal s
eval' (Symbol s) = lookupVar s
eval' (List exprs) = do
    vals <- mapM eval exprs
    return $ ListVal vals
eval' (Define var expr) = do
    val <- eval expr
    _ <- defineVar var val
    return val
eval' (If cond thenExpr elseExpr) = do
    condVal <- eval cond
    case condVal of
        BoolVal True  -> eval thenExpr
        BoolVal False -> eval elseExpr
        _             -> throwError (TypeMismatch "Boolean" (getType condVal))
eval' (Lambda params body) = asks (FuncVal params body)
eval' (Call funcExpr args) = do
    funcVal <- eval funcExpr
    case funcVal of
        FuncVal params body env -> do
            if length params /= length args
                then throwError $ InvalidArguments "Wrong number of arguments"
                else do
                    argVals <- mapM eval args
                    local (const env) $ bindArgs params argVals >> eval body
        PrimFunc f -> do
            argVals <- mapM eval args
            f argVals
        _ -> throwError $ NotAFunction (getType funcVal)
eval' _ = throwError $ Default "Unsupported expression"

evalQuote :: Expr -> Eval Value
evalQuote (Number n) = return $ IntVal n
evalQuote (Boolean b) = return $ BoolVal b
evalQuote (StringLiteral s) = return $ StringVal s
evalQuote (Symbol s) = return $ SymbolVal s
evalQuote (List exprs) = do
    vals <- mapM evalQuote exprs
    return $ ListVal vals
evalQuote (QuotedList exprs) = do
    vals <- mapM evalQuote exprs
    return $ ListVal vals
evalQuote _ = throwError $ InvalidArguments "Expression non supportée dans quote"

runProgram :: [Expr] -> IO ()
runProgram exprs = do
  env <- emptyEnv primitives
  result <- runExceptT (runReaderT (evalProgram exprs) env)
  case result of
    Left err -> do
      hPutStrLn stderr ("Error: " ++ show err)
      exitWith (ExitFailure 84)
    Right _ -> return ()

evalProgram :: [Expr] -> Eval Value
evalProgram [] = return NullVal
evalProgram [expr] = do
    val <- eval expr
    liftIO $ print val
    return val
evalProgram (expr:exprs) = do
    val <- eval expr
    liftIO $ print val
    evalProgram exprs

apply :: Value -> [Value] -> Eval Value
apply (PrimFunc f) args = f args
apply (FuncVal params body closureEnv) args = do
    if length params /= length args
        then throwError $ InvalidArguments "Wrong number of arguments"
        else do
            newEnv <- liftIO $ newIORef Map.empty
            parentEnv <- liftIO $ readIORef closureEnv
            liftIO $ modifyIORef newEnv (Map.union parentEnv)
            local (const newEnv) $ do
                zipWithM_ defineVar params args
                eval body
apply _ _ = throwError (NotAFunction "Not a function")

evalQuoted :: SExpr -> Eval Value
evalQuoted sexpr = case sexpr of
    SList exprs -> ListVal <$> mapM evalQuoted exprs
    SInt n      -> return $ IntVal n
    SBool b     -> return $ BoolVal b
    SSymbol s   -> return $ SymbolVal s

bindArgs :: [String] -> [Value] -> Eval ()
bindArgs params args =
    if length params /= length args
        then throwError $ InvalidArguments "Wrong number of arguments"
        else zipWithM_ defineVar params args
