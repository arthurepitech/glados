module TestHelper (
    runTestEval
) where

import Common.Types
import Control.Monad.Except
import Control.Monad.Reader
import Interpreter.Environment (initializeEnv)
import Interpreter.Evaluator   (eval)

runTestEval :: Eval Value -> IO (Either TypeError Value)
runTestEval evalExpr = do
    env <- initializeEnv eval
    let ctx = EvalContext env 0
    runExceptT $ runReaderT evalExpr ctx
