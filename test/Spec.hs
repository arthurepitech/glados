module Main where

import Test.Hspec
import qualified TestPythonParser
import qualified TestPythonEvaluator 
import qualified TestPythonInterpreter
import qualified TestPythonTypes
import qualified TestIntegration

main :: IO ()
main = hspec $ do
  describe "Python Interpreter Tests" $ do
    TestPythonTypes.spec
    TestPythonParser.spec
    TestPythonEvaluator.spec 
    TestPythonInterpreter.spec
    TestIntegration.spec 