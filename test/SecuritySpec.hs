module SecuritySpec (spec) where

import           Builtins             (primitives)
import           Control.Monad.Except
import           Control.Monad.Reader
import           Environment          (emptyEnv)
import           Evaluator
import           Test.Hspec
import           Types

runSecurityTest :: Eval Value -> IO (Either TypeError Value)
runSecurityTest eval = do
    env <- emptyEnv primitives
    runExceptT $ runReaderT eval env

spec :: Spec
spec = do
  describe "Language Security and Robustness" $ do
    describe "Type Safety" $ do
      it "prevents addition of non-numbers" $ do
        result <- runSecurityTest $ eval (Call (Symbol "+") [Boolean True, Number 42])
        result `shouldBe` Left (TypeMismatch "Integer" "Boolean")

      it "prevents division by zero" $ do
        result <- runSecurityTest $ eval (Call (Symbol "div") [Number 10, Number 0])
        result `shouldBe` Left DivisionByZero

      it "prevents modulo by zero" $ do
        result <- runSecurityTest $ eval (Call (Symbol "mod") [Number 10, Number 0])
        result `shouldBe` Left DivisionByZero

    describe "Function Safety" $ do
      it "checks argument count for primitives" $ do
        result <- runSecurityTest $ eval (Call (Symbol "+") [Number 1])
        result `shouldBe` Left (InvalidArguments "Wrong number of arguments")

      it "checks argument count for user functions" $ do
        result <- runSecurityTest $ eval (Call (Lambda ["x", "y"] (Symbol "x")) [Number 1])
        result `shouldBe` Left (InvalidArguments "Wrong number of arguments")

      it "prevents calling non-functions" $ do
        result <- runSecurityTest $ eval (Call (Number 42) [Number 1])
        result `shouldBe` Left (NotAFunction "Integer")

    describe "List Safety" $ do
      it "prevents car on empty list" $ do
        result <- runSecurityTest $ eval (Call (Symbol "car") [QuotedList []])
        result `shouldBe` Left EmptyList

      it "prevents car on non-list" $ do
        result <- runSecurityTest $ eval (Call (Symbol "car") [Number 42])
        result `shouldBe` Left (TypeMismatch "List" "Integer")
