module Interpreter.EvaluatorSpec (spec) where

import           Common.Types
import           Control.Monad.Except
import           Control.Monad.Reader
import           Interpreter.Builtins    (primitives)
import           Interpreter.Environment (emptyEnv)
import           Interpreter.Evaluator
import           Test.Hspec

runEval :: Eval Value -> IO (Either TypeError Value)
runEval eval = do
    env <- emptyEnv primitives
    runExceptT $ runReaderT eval env

spec :: Spec
spec = do
  describe "Evaluator.eval" $ do
    it "evaluates numbers" $ do
      result <- runEval $ eval (Number 42)
      result `shouldBe` Right (IntVal 42)

    it "evaluates strings" $ do
      result <- runEval $ eval (StringLiteral "hello")
      result `shouldBe` Right (StringVal "hello")

    it "evaluates booleans" $ do
      result <- runEval $ eval (Boolean True)
      result `shouldBe` Right (BoolVal True)

    it "evaluates quoted expressions" $ do
      result <- runEval $ eval (Quote (Number 42))
      result `shouldBe` Right (IntVal 42)

    it "evaluates quoted lists" $ do
      result <- runEval $ eval (QuotedList [Number 1, Number 2])
      result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

    describe "arithmetic operations" $ do
      it "evaluates addition" $ do
        result <- runEval $ eval (Call (Symbol "+") [Number 1, Number 2])
        result `shouldBe` Right (IntVal 3)

      it "evaluates subtraction" $ do
        result <- runEval $ eval (Call (Symbol "-") [Number 5, Number 3])
        result `shouldBe` Right (IntVal 2)

      it "evaluates multiplication" $ do
        result <- runEval $ eval (Call (Symbol "*") [Number 4, Number 3])
        result `shouldBe` Right (IntVal 12)

      it "evaluates division" $ do
        result <- runEval $ eval (Call (Symbol "div") [Number 10, Number 2])
        result `shouldBe` Right (IntVal 5)

    describe "list operations" $ do
      it "evaluates car" $ do
        result <- runEval $ eval (Call (Symbol "car") [QuotedList [Number 1, Number 2]])
        result `shouldBe` Right (IntVal 1)

      it "evaluates cdr" $ do
        result <- runEval $ eval (Call (Symbol "cdr") [QuotedList [Number 1, Number 2]])
        result `shouldBe` Right (ListVal [IntVal 2])

      it "evaluates cons" $ do
        result <- runEval $ eval (Call (Symbol "cons") [Number 1, QuotedList [Number 2]])
        result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

      it "evaluates list" $ do
        result <- runEval $ eval (Call (Symbol "list") [Number 1, Number 2])
        result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

    describe "predicates" $ do
      it "evaluates null?" $ do
        result <- runEval $ eval (Call (Symbol "null?") [QuotedList []])
        result `shouldBe` Right (BoolVal True)

      it "evaluates list?" $ do
        result <- runEval $ eval (Call (Symbol "list?") [QuotedList []])
        result `shouldBe` Right (BoolVal True)

    describe "complex expressions" $ do
      it "evaluates nested function calls" $ do
        let expr = Call (Symbol "+") [
              Call (Symbol "*") [Number 2, Number 3],
              Call (Symbol "-") [Number 10, Number 5]
              ]
        result <- runEval $ eval expr
        result `shouldBe` Right (IntVal 11)

      it "evaluates factorial function" $ do
        let factDef = Define "fact" (Lambda ["n"]
              (If (Call (Symbol "eq?") [Symbol "n", Number 1])
                  (Number 1)
                  (Call (Symbol "*") [Symbol "n",
                    Call (Symbol "fact") [Call (Symbol "-") [Symbol "n", Number 1]]])))
        let factCall = Call (Symbol "fact") [Number 5]
        result <- runEval $ do
          _ <- eval factDef
          eval factCall
        result `shouldBe` Right (IntVal 120)
