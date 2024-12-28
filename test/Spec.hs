module Main where

import qualified Common.SecuritySpec
import qualified Common.TypesSpec
import qualified Interpreter.BuiltinsSpec
import qualified Interpreter.EnvironmentSpec
import qualified Interpreter.EvaluatorSpec
import qualified Interpreter.ParserSpec
import           Test.Hspec

main :: IO ()
main = hspec $ do
  describe "Common" $ do
    describe "Security" Common.SecuritySpec.spec
    describe "Types" Common.TypesSpec.spec
  
  describe "Interpreter" $ do
    describe "Builtins" Interpreter.BuiltinsSpec.spec
    describe "Environment" Interpreter.EnvironmentSpec.spec
    describe "Evaluator" Interpreter.EvaluatorSpec.spec
    describe "Parser" Interpreter.ParserSpec.spec
