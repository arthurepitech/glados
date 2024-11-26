module Main where

import Parser (parseProgram, sexprToExpr)
import Evaluator (evalProgram)
import Types
import Builtins (primitives)
import Environment (emptyEnv)
import System.Environment (getArgs)
import System.IO
import Control.Monad.Except
import Control.Monad.Reader
import System.Exit (exitWith, ExitCode(..))

handleError :: TypeError -> String
handleError (TypeMismatch expected got) = 
    "Type error: expected " ++ expected ++ " but got " ++ got
handleError (UnboundVariable var) = 
    "Unbound variable: " ++ var
handleError (InvalidArguments msg) = 
    "Invalid arguments: " ++ msg
handleError DivisionByZero = 
    "Error: division by zero"
handleError EmptyList = 
    "Error: operation on empty list"
handleError (NotAFunction t) = 
    "Error: expected function but got " ++ t

main :: IO ()
main = do
    input <- getContents
    case parseProgram input of
        Left err -> do
            hPutStrLn stderr $ "Syntax error: " ++ show err
            exitWith (ExitFailure 84)
        Right sexprs -> do
            case mapM sexprToExpr sexprs of
                Left err -> do
                    hPutStrLn stderr $ "Conversion error: " ++ err
                    exitWith (ExitFailure 84)
                Right exprs -> do
                    env <- emptyEnv primitives
                    result <- runExceptT $ runReaderT (evalProgram exprs) env
                    case result of
                        Left err -> do
                            hPutStrLn stderr $ handleError err
                            exitWith (ExitFailure 84)
                        Right val -> print val
