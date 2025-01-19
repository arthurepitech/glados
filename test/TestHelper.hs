module TestHelper where

import Language.Python.Types
import Language.Python.Evaluator
import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad.Except

evalExpr :: PyExpr -> IO (Either String PyValue)
evalExpr expr = runExceptT $ runReaderT (eval expr) Map.empty

evalWithEnv :: PyExpr -> PyEnv -> IO (Either String PyValue)
evalWithEnv expr env = runExceptT $ runReaderT (eval expr) env

makeTestEnv :: [(String, PyValue)] -> PyEnv
makeTestEnv = Map.fromList 