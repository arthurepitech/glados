module Interpreter.BuiltinsSpec (spec) where

import           Common.Types
import           Control.Monad.Except
import           Control.Monad.Reader
import           Interpreter.Builtins
import           Interpreter.Environment
import           Test.Hspec

runBuiltinTest :: [Value] -> (([Value] -> Eval Value)) -> IO (Either TypeError Value)
runBuiltinTest args f = do
    env <- emptyEnv primitives
    runExceptT $ runReaderT (f args) env

spec :: Spec
spec = do
  describe "Builtins" $ do
    describe "Numeric operations" $ do
      it "adds numbers correctly" $ do
        result <- runBuiltinTest [IntVal 1, IntVal 2] numericAdd
        result `shouldBe` Right (IntVal 3)

      it "handles division by zero" $ do
        result <- runBuiltinTest [IntVal 1, IntVal 0] numericDiv
        result `shouldBe` Left DivisionByZero

    describe "List operations" $ do
      it "constructs lists with cons" $ do
        result <- runBuiltinTest [IntVal 1, ListVal [IntVal 2]] consFunc
        result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

      it "gets car of list" $ do
        result <- runBuiltinTest [ListVal [IntVal 1, IntVal 2]] carFunc
        result `shouldBe` Right (IntVal 1)

    describe "Boolean operations" $ do
      it "implements and correctly" $ do
        result <- runBuiltinTest [BoolVal True, BoolVal True] andFunc
        result `shouldBe` Right (BoolVal True)
