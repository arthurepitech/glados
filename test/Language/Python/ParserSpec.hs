module Language.Python.ParserSpec (spec) where

import Test.Hspec
import Language.Python.Parser
import Language.Python.Types

spec :: Spec
spec = do
    describe "Parser Python" $ do
        it "parse correctement une expression simple" $ do
            parsePython "42" `shouldBe` Right [PyLit (PyInt 42)]
            
        it "parse correctement une assignation" $ do
            parsePython "x = 42" `shouldBe` 
                Right [PyAssign "x" (PyLit (PyInt 42))]
            
        it "parse correctement une fonction" $ do
            parsePython "def foo(x):\n    return x" `shouldBe`
                Right [PyFuncDef "foo" ["x"] (PyReturn (PyVar "x"))]
                
        it "parse correctement les opérations arithmétiques" $ do
            parsePython "1 + 2 * 3" `shouldBe`
                Right [PyBinOp "+" (PyLit (PyInt 1)) 
                        (PyBinOp "*" (PyLit (PyInt 2)) (PyLit (PyInt 3)))] 