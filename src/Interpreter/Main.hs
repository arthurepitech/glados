module Interpreter.Main (main) where

import Common.Environment.Types (defineVar, lookupVar)
import Common.Types
import Control.Monad.Except
import Control.Monad.Reader
import Interpreter.Environment  (initializeEnv)
import Interpreter.Evaluator    (eval, evalProgram)
import Interpreter.Parser       (parseProgram, sexprToExpr)
import System.Exit
import System.IO

handleError :: TypeError -> String
handleError (TypeMismatch expected got) =
    "Type error: expected " ++ expected ++ " but got " ++ got
handleError (UnboundVariable var) =
    "Unbound variable: " ++ var
handleError (InvalidArguments msg) =
    "Error: " ++ msg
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

-- Nouvelle fonction pour évaluer une seule expression
evalSingleExpr :: EvalContext -> Expr -> IO Value
evalSingleExpr ctx expr = do
    result <- runExceptT $ runReaderT (eval expr) ctx
    case result of
        Left err -> do
            hPutStrLn stderr $ handleError err
            return NullVal  -- Retourne NullVal en cas d'erreur
        Right val -> return val

-- Fonction modifiée pour évaluer le programme
evalProgramSafely :: EvalContext -> [Expr] -> IO ()
evalProgramSafely _ [] = return ()
evalProgramSafely ctx (expr:exprs) = do
    val <- evalSingleExpr ctx expr
    print val
    evalProgramSafely ctx exprs

main :: IO ()
main = do
    input <- getContents
    case parseProgram input of
        Left err -> do
            hPutStrLn stderr $ "Syntax error: " ++ show err
            exitWith (ExitFailure 84)
        Right sexprs -> 
            case mapM sexprToExpr sexprs of
                Left err -> do
                    hPutStrLn stderr $ "Conversion error: " ++ err
                    exitWith (ExitFailure 84)
                Right exprs -> do
                    env <- initializeEnv eval
                    let ctx = EvalContext env 0
                    evalProgramSafely ctx exprs  -- Utilise la nouvelle fonction
