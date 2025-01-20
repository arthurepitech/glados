module TestIntegration (spec) where

import Test.Hspec
import Language.Python.Interpreter
import System.IO.Temp
import System.IO

spec :: Spec
spec = describe "Integration Tests" $ do
  describe "Test Files" $ do
    it "executes arithmetic.py correctly" $ do
      contents <- readFile "test/files/arithmetic.py"
      runFileContent contents `shouldReturn` ()
      
    it "executes strings.py correctly" $ do
      contents <- readFile "test/files/strings.py"
      runFileContent contents `shouldReturn` ()
      
    it "executes lists.py correctly" $ do
      contents <- readFile "test/files/lists.py"
      runFileContent contents `shouldReturn` ()
      
    it "executes functions.py correctly" $ do
      contents <- readFile "test/files/functions.py"
      runFileContent contents `shouldReturn` () 