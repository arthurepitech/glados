module Interpreter.Environment (
    initializeEnv,
    module Common.Environment.Types
) where

import           Common.Environment.Types
import           Common.Primitives        (initPrimitives)
import           Common.Types
import           Control.Monad.Except
import           Control.Monad.Reader
import           Data.IORef
import qualified Data.Map                 as Map

-- | Crée un environnement initialisé avec les primitives
initializeEnv :: (Expr -> Eval Value) -> IO Env
initializeEnv evalFunc = initEnv (initPrimitives evalFunc)
