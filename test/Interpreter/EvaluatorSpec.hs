module Interpreter.EvaluatorSpec (spec) where

import Common.Types
import Control.Monad.Except
import Control.Monad.Reader
import Interpreter.Environment (initializeEnv)
import Interpreter.Evaluator   (eval)
import Test.Hspec

runEvalTest :: Eval Value -> IO (Either TypeError Value)
runEvalTest evalExpr = do
    env <- initializeEnv eval
    let ctx = EvalContext env 0
    runExceptT $ runReaderT evalExpr ctx

spec :: Spec
spec = do
  describe "Evaluator.eval" $ do
    it "evaluates numbers" $ do
      result <- runEvalTest $ eval (Number 42)
      result `shouldBe` Right (IntVal 42)

    it "evaluates strings" $ do
      result <- runEvalTest $ eval (StringLiteral "hello")
      result `shouldBe` Right (StringVal "hello")

    it "evaluates booleans" $ do
      result <- runEvalTest $ eval (Boolean True)
      result `shouldBe` Right (BoolVal True)

    it "evaluates quoted expressions" $ do
      result <- runEvalTest $ eval (Quote (Number 42))
      result `shouldBe` Right (IntVal 42)

    it "evaluates quoted lists" $ do
      result <- runEvalTest $ eval (QuotedList [Number 1, Number 2])
      result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

    describe "arithmetic operations" $ do
      it "evaluates addition" $ do
        result <- runEvalTest $ eval (Call (Symbol "+") [Number 1, Number 2])
        result `shouldBe` Right (IntVal 3)

      it "evaluates subtraction" $ do
        result <- runEvalTest $ eval (Call (Symbol "-") [Number 5, Number 3])
        result `shouldBe` Right (IntVal 2)

      it "evaluates multiplication" $ do
        result <- runEvalTest $ eval (Call (Symbol "*") [Number 4, Number 3])
        result `shouldBe` Right (IntVal 12)

      it "evaluates division" $ do
        result <- runEvalTest $ eval (Call (Symbol "div") [Number 10, Number 2])
        result `shouldBe` Right (IntVal 5)

    describe "list operations" $ do
      it "evaluates car" $ do
        result <- runEvalTest $ eval (Call (Symbol "car") [QuotedList [Number 1, Number 2]])
        result `shouldBe` Right (IntVal 1)

      it "evaluates cdr" $ do
        result <- runEvalTest $ eval (Call (Symbol "cdr") [QuotedList [Number 1, Number 2]])
        result `shouldBe` Right (ListVal [IntVal 2])

      it "evaluates cons" $ do
        result <- runEvalTest $ eval (Call (Symbol "cons") [Number 1, QuotedList [Number 2]])
        result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

      it "evaluates list" $ do
        result <- runEvalTest $ eval (Call (Symbol "list") [Number 1, Number 2])
        result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

    describe "predicates" $ do
      it "evaluates null?" $ do
        result <- runEvalTest $ eval (Call (Symbol "null?") [QuotedList []])
        result `shouldBe` Right (BoolVal True)

      it "evaluates list?" $ do
        result <- runEvalTest $ eval (Call (Symbol "list?") [QuotedList []])
        result `shouldBe` Right (BoolVal True)

    describe "complex expressions" $ do
      it "evaluates nested function calls" $ do
        let expr = Call (Symbol "+") [
              Call (Symbol "*") [Number 2, Number 3],
              Call (Symbol "-") [Number 10, Number 5]
              ]
        result <- runEvalTest $ eval expr
        result `shouldBe` Right (IntVal 11)

      it "evaluates factorial function" $ do
        let factDef = Define "factorial" (Lambda ["n"]
              (If (Call (Symbol "eq?") [Symbol "n", Number 1])
                  (Number 1)
                  (Call (Symbol "*") [Symbol "n",
                    Call (Symbol "factorial") [Call (Symbol "-") [Symbol "n", Number 1]]])))
        let factCall = Call (Symbol "factorial") [Number 5]
        result <- runEvalTest $ do
          _ <- eval factDef
          eval factCall
        result `shouldBe` Right (IntVal 120)

    describe "advanced expressions" $ do
      it "evaluates nested let expressions" $ do
        let expr = Call (Lambda ["x"]
                    (Call (Lambda ["y"]
                      (Call (Symbol "+") [Symbol "x", Symbol "y"]))
                      [Number 2]))
                    [Number 1]
        result <- runEvalTest $ eval expr
        result `shouldBe` Right (IntVal 3)

      it "handles recursive functions" $ do
        let sumDef = Define "sum" (Lambda ["n"]
              (If (Call (Symbol "eq?") [Symbol "n", Number 0])
                  (Number 0)
                  (Call (Symbol "+") [Symbol "n",
                    Call (Symbol "sum") [Call (Symbol "-") [Symbol "n", Number 1]]])))
        let sumCall = Call (Symbol "sum") [Number 5]
        result <- runEvalTest $ do
          _ <- eval sumDef
          eval sumCall
        result `shouldBe` Right (IntVal 15)

      it "evaluates complex list operations" $ do
        let expr = Call (Symbol "map")
              [Lambda ["x"] (Call (Symbol "*") [Symbol "x", Number 2]),
               QuotedList [Number 1, Number 2, Number 3]]
        result <- runEvalTest $ eval expr
        result `shouldBe` Right (ListVal [IntVal 2, IntVal 4, IntVal 6])

    describe "error handling" $ do
      it "handles type errors in complex expressions" $ do
        let expr = Call (Symbol "+")
              [Call (Symbol "*") [Number 2, Boolean True],
               Number 3]
        result <- runEvalTest $ eval expr
        result `shouldBe` Left (TypeMismatch "Integer" "Boolean")

      it "handles unbound variables in nested scopes" $ do
        let expr = Call (Lambda ["x"]
                    (Call (Symbol "+") [Symbol "x", Symbol "y"]))
                  [Number 1]
        result <- runEvalTest $ eval expr
        result `shouldBe` Left (UnboundVariable "y")
