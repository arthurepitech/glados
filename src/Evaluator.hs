module Evaluator (eval, runProgram) where

import Types
import Environment
import Control.Monad.Except
import Control.Monad.Reader
import qualified Data.Map as Map
import Data.IORef (newIORef, readIORef)
import Builtins (primitives)
import System.IO
import System.Exit

eval :: Expr -> Eval Value
eval (Number n) = return $ IntVal n
eval (Boolean b) = return $ BoolVal b
eval (Symbol s) = lookupVar s
eval (List exprs) = do
    evaluatedExprs <- mapM eval exprs
    return $ ListVal evaluatedExprs
eval (Quote expr) = evalQuoted expr
eval (Define var expr) = do
  val <- eval expr
  defineVar var val
  return val
eval (Lambda params body) = do
  env <- ask
  return $ FuncVal params body env
eval (Call funcExpr args) = do
  funcVal <- eval funcExpr
  argVals <- mapM eval args
  apply funcVal argVals
eval (If cond thenExpr elseExpr) = do
    condVal <- eval cond
    case condVal of
        BoolVal False -> eval elseExpr
        _ -> eval thenExpr
eval _ = throwError "Unsupported expression"

runProgram :: [Expr] -> IO ()
runProgram exprs = do
  env <- emptyEnv primitives
  result <- runExceptT (runReaderT (evalProgram exprs) env)
  case result of
    Left err -> do
      hPutStrLn stderr ("Error: " ++ err)
      exitWith (ExitFailure 84)
    Right _ -> return ()

evalProgram :: [Expr] -> Eval Value
evalProgram [] = return $ BoolVal True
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
apply (FuncVal params body closure) args =
  if length params /= length args
    then throwError "Wrong number of arguments"
    else do
      envMap <- liftIO $ readIORef closure
      env <- liftIO $ newIORef envMap
      local (const env) $ do
        zipWithM_ defineVar params args
        eval body
apply _ _ = throwError "Not a function"

evalQuoted :: SExpr -> Eval Value
evalQuoted sexpr = case sexpr of
    SList exprs -> ListVal <$> mapM evalQuoted exprs
    SInt n -> return $ IntVal n
    SBool b -> return $ BoolVal b
    SSymbol s -> return $ SymbolVal s
