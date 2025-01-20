module Language.Python.EvaluatorSpec (spec) where

import Test.Hspec
import Language.Python.Evaluator
import Language.Python.Types
import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad.Except

spec :: Spec
spec = do
    describe "Evaluateur Python" $ do
        it "évalue correctement les expressions simples" $ do
            result <- runExceptT $ runReaderT (eval (PyLit (PyInt 42))) Map.empty
            result `shouldBe` Right (PyInt 42)
            
        it "évalue correctement les opérations arithmétiques" $ do
            let expr = PyBinOp "+" (PyLit (PyInt 1)) (PyLit (PyInt 2))
            result <- runExceptT $ runReaderT (eval expr) Map.empty
            result `shouldBe` Right (PyInt 3)
            
        it "gère correctement les variables" $ do
            let env = Map.fromList [("x", PyInt 42)]
            result <- runExceptT $ runReaderT (eval (PyVar "x")) env
            result `shouldBe` Right (PyInt 42) 