module TestPythonTypes (spec) where

import Test.Hspec
import Language.Python.Types

spec :: Spec
spec = describe "Python Types" $ do
  describe "PyValue" $ do
    it "compare correctly PyInt and PyFloat" $ do
      PyInt 5 `shouldBe` PyFloat 5.0
      
    it "converts values to float correctly" $ do
      toFloat (PyInt 42) `shouldBe` 42.0
      toFloat (PyFloat 3.14) `shouldBe` 3.14
      
    it "shows values correctly" $ do
      show (PyInt 42) `shouldBe` "42"
      show (PyString "hello") `shouldBe` "\"hello\""
      show (PyList [PyInt 1, PyInt 2]) `shouldBe` "[1 2]" 