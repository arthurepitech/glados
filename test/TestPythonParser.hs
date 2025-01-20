module TestPythonParser (spec) where

import Test.Hspec
import Language.Python.Parser
import Language.Python.Types
import Text.ParserCombinators.Parsec (parse)

spec :: Spec 
spec = describe "Python Parser" $ do
  describe "Literals" $ do
    it "parses integers" $ do
      case parse expr "test" "42" of
        Right result -> result `shouldBe` PyLit (PyInt 42)
        Left err -> expectationFailure $ show err
      
    it "parses floats" $ do
      case parse expr "test" "3.14" of
        Right result -> result `shouldBe` PyLit (PyFloat 3.14)
        Left err -> expectationFailure $ show err
      
    it "parses strings" $ do
      case parse expr "test" "\"hello\"" of
        Right result -> result `shouldBe` PyLit (PyString "hello")
        Left err -> expectationFailure $ show err
      
  describe "Expressions" $ do
    it "parses binary operations" $ do
      case parse expr "test" "1 + 2" of
        Right result -> result `shouldBe` 
          PyBinOp "+" (PyLit (PyInt 1)) (PyLit (PyInt 2))
        Left err -> expectationFailure $ show err
        
    it "parses function calls" $ do
      case parse expr "test" "print(42)" of
        Right result -> result `shouldBe`
          PyFuncCall "print" [PyLit (PyInt 42)]
        Left err -> expectationFailure $ show err 