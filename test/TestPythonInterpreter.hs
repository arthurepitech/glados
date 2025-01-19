module TestPythonInterpreter (spec) where

import Test.Hspec
import Language.Python.Interpreter
import Language.Python.Types
import System.IO.Temp
import System.IO

spec :: Spec
spec = describe "Python Interpreter" $ do
  describe "File execution" $ do
    it "executes simple Python files" $ do
      withSystemTempFile "test.py" $ \path handle -> do
        hPutStrLn handle "print(42)"
        hClose handle
        contents <- readFile path
        runFile path contents `shouldReturn` ()
        
  describe "REPL" $ do
    it "evaluates simple expressions" $ 
      pendingWith "REPL tests to be implemented" 