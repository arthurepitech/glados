module Interpreter.BuiltinsSpec (spec) where

import Common.Types
import Common.Primitives
import Control.Monad.Except
import Control.Monad.Reader
import Interpreter.Environment (initializeEnv)
import Interpreter.Evaluator (eval)
import Test.Hspec

runBuiltinTest :: [Value] -> (([Value] -> Eval Value)) -> IO (Either TypeError Value)
runBuiltinTest args f = do
    env <- initializeEnv eval
    let ctx = EvalContext env 0
    runExceptT $ runReaderT (f args) ctx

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

      it "handles negative numbers in subtraction" $ do
        result <- runBuiltinTest [IntVal (-5), IntVal 3] numericSub
        result `shouldBe` Right (IntVal (-8))

      it "handles zero in multiplication" $ do
        result <- runBuiltinTest [IntVal 0, IntVal 42] numericMul
        result `shouldBe` Right (IntVal 0)

      it "handles modulo correctly" $ do
        result <- runBuiltinTest [IntVal 7, IntVal 3] numericMod
        result `shouldBe` Right (IntVal 1)

    describe "List operations" $ do
      it "constructs lists with cons" $ do
        result <- runBuiltinTest [IntVal 1, ListVal [IntVal 2]] consFunc
        result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

      it "gets car of list" $ do
        result <- runBuiltinTest [ListVal [IntVal 1, IntVal 2]] carFunc
        result `shouldBe` Right (IntVal 1)

      it "handles nested lists with cons" $ do
        result <- runBuiltinTest [ListVal [IntVal 1], ListVal [IntVal 2, IntVal 3]] appendFunc
        result `shouldBe` Right (ListVal [IntVal 1, IntVal 2, IntVal 3])

      it "checks list predicates correctly" $ do
        result <- runBuiltinTest [ListVal []] nullFunc
        result `shouldBe` Right (BoolVal True)

        result2 <- runBuiltinTest [ListVal [IntVal 1]] nullFunc
        result2 `shouldBe` Right (BoolVal False)

    describe "Boolean operations" $ do
      it "implements and correctly" $ do
        result <- runBuiltinTest [BoolVal True, BoolVal True] andFunc
        result `shouldBe` Right (BoolVal True)

    describe "Comparison operations" $ do
      it "implements diff (!= operator) correctly" $ do
        result <- runBuiltinTest [IntVal 1, IntVal 2] diffFunc
        result `shouldBe` Right (BoolVal True)

        result2 <- runBuiltinTest [IntVal 1, IntVal 1] diffFunc
        result2 `shouldBe` Right (BoolVal False)

        result3 <- runBuiltinTest [StringVal "a", StringVal "b"] diffFunc
        result3 `shouldBe` Right (BoolVal True)

        result4 <- runBuiltinTest [BoolVal True, BoolVal False] diffFunc
        result4 `shouldBe` Right (BoolVal True)

      it "handles invalid arguments for diff" $ do
        result <- runBuiltinTest [] diffFunc
        result `shouldBe` Left (InvalidArguments "Invalid arguments to !=")

        result2 <- runBuiltinTest [IntVal 1] diffFunc
        result2 `shouldBe` Left (InvalidArguments "Invalid arguments to !=")

        result3 <- runBuiltinTest [IntVal 1, IntVal 2, IntVal 3] diffFunc
        result3 `shouldBe` Left (InvalidArguments "Invalid arguments to !=")

      it "compares numbers correctly with <=" $ do
        result <- runBuiltinTest [IntVal 5, IntVal 5] lessOrEqual
        result `shouldBe` Right (BoolVal True)

      it "compares numbers correctly with >=" $ do
        result <- runBuiltinTest [IntVal 5, IntVal 3] greaterOrEqual
        result `shouldBe` Right (BoolVal True)

    describe "String operations" $ do
      it "concatenates strings correctly" $ do
        result <- runBuiltinTest [StringVal "hello ", StringVal "world"] stringAppend
        result `shouldBe` Right (StringVal "hello world")

      it "gets string length correctly" $ do
        result <- runBuiltinTest [StringVal "hello"] stringLength
        result `shouldBe` Right (IntVal 5)
