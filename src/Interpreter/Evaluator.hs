module Interpreter.Evaluator where

import           Common.Types
import           Control.Monad.Except
import           Control.Monad.Reader
import           Data.IORef              (modifyIORef, newIORef, readIORef)
import qualified Data.Map                as Map
import           Interpreter.Builtins    (primitives)
import           Interpreter.Environment
import           System.Exit
import           System.IO

eval :: Expr -> Eval Value
eval (Quote expr) = evalQuote expr
eval (QuotedList exprs) = do
    vals <- mapM evalQuote exprs
    return $ ListVal vals
eval (StringLiteral s)
    | length s > 100000 = throwError $ InvalidArguments "String too long"
    | otherwise = return $ StringVal s
eval (List []) = return $ ListVal []
eval (List (Symbol "quote" : [x])) = evalQuote x
eval (Call (Symbol name) args) = do
    func <- lookupVar name
    case func of
        PrimFunc f -> do
            evaledArgs <- mapM eval args
            f evaledArgs
        FuncVal params body env -> do
            if length params /= length args
                then throwError $ InvalidArguments "Wrong number of arguments"
                else do
                    evaledArgs <- mapM eval args
                    local (const env) $ do
                        zipWithM_ defineVar params evaledArgs
                        eval body
        _ -> throwError $ NotAFunction (getType func)
eval expr = eval' expr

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
    argVals <- mapM eval args
    apply funcVal argVals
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
evalProgram (expr:exprs) = do
    val <- eval expr
    liftIO $ print val
    if null exprs
        then return val
        else evalProgram exprs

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
apply val _ = throwError (NotAFunction (getType val))

evalQuoted :: SExpr -> Eval Value
evalQuoted sexpr = case sexpr of
    SList exprs -> ListVal <$> mapM evalQuoted exprs
    SInt n      -> return $ IntVal n
    SBool b     -> return $ BoolVal b
    SSymbol s   -> return $ SymbolVal s
    SString s   -> return $ StringVal s

bindArgs :: [String] -> [Value] -> Eval ()
bindArgs params args =
    if length params /= length args
        then throwError $ InvalidArguments "Wrong number of arguments"
        else zipWithM_ defineVar params args
