module TestPythonEvaluator (spec) where

import Test.Hspec
import Language.Python.Evaluator
import Language.Python.Types
import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad.Except

spec :: Spec
spec = describe "Python Evaluator" $ do
  describe "Arithmetic operations" $ do
    it "evaluates addition" $ do
      let expr = PyBinOp "+" (PyLit (PyInt 2)) (PyLit (PyInt 3))
      result <- runExceptT $ runReaderT (eval expr) Map.empty
      result `shouldBe` Right (PyInt 5)
      
    it "evaluates string concatenation" $ do
      let expr = PyBinOp "+" (PyLit (PyString "Hello")) (PyLit (PyString " World"))
      result <- runExceptT $ runReaderT (eval expr) Map.empty
      result `shouldBe` Right (PyString "Hello World")
      
  describe "Function calls" $ do
    it "evaluates simple function calls" $ do
      let env = Map.fromList [("f", PyFunction ["x"] (PyVar "x") Map.empty)]
      let expr = PyFuncCall "f" [PyLit (PyInt 42)]
      result <- runExceptT $ runReaderT (eval expr) env
      result `shouldBe` Right (PyInt 42) 