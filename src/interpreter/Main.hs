module Interpreter.Main where

import           Common.Types
import           Control.Monad.Except    (runExceptT)
import           Control.Monad.Reader    (runReaderT)
import           Interpreter.Builtins     (primitives)
import           Interpreter.Environment  (emptyEnv)
import           Interpreter.Evaluator    (evalProgram)
import           Interpreter.Parser       (parseProgram, sexprToExpr)
import           System.Exit             (ExitCode (..), exitWith)
import           System.IO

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
handleError (InvalidExpression msg) =
    "Invalid expression: " ++ msg
handleError (Default msg) =
    "Error: " ++ msg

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
                        Right _ -> return ()
