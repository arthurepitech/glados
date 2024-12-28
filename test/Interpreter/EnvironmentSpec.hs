module Interpreter.EnvironmentSpec (spec) where

import Common.Environment.Types
import Common.Types
import Control.Monad.Except
import Control.Monad.Reader
import Interpreter.Environment  (initializeEnv)
import Interpreter.Evaluator    (eval)
import Test.Hspec

runEnvTest :: Eval Value -> IO (Either TypeError Value)
runEnvTest evalExpr = do
    env <- initializeEnv eval
    let ctx = EvalContext env 0
    runExceptT $ runReaderT evalExpr ctx

spec :: Spec
spec = do
  describe "Environment" $ do
    it "looks up primitives" $ do
      result <- runEnvTest $ lookupVar "+"
      case result of
        Right (PrimFunc _) -> return ()
        _                  -> expectationFailure "Expected primitive function"

    it "defines and looks up variables" $ do
      result <- runEnvTest $ do
        _ <- defineVar "x" (IntVal 42)
        lookupVar "x"
      result `shouldBe` Right (IntVal 42)

    it "handles undefined variables" $ do
      result <- runEnvTest $ lookupVar "undefined"
      result `shouldBe` Left (UnboundVariable "undefined")

    it "allows variable redefinition" $ do
      result <- runEnvTest $ do
        _ <- defineVar "x" (IntVal 42)
        _ <- defineVar "x" (IntVal 24)
        lookupVar "x"
      result `shouldBe` Right (IntVal 24)

    it "maintains separate bindings" $ do
      result <- runEnvTest $ do
        _ <- defineVar "x" (IntVal 1)
        _ <- defineVar "y" (IntVal 2)
        x <- lookupVar "x"
        y <- lookupVar "y"
        return $ ListVal [x, y]
      result `shouldBe` Right (ListVal [IntVal 1, IntVal 2])

    it "preserves primitives after definitions" $ do
      result <- runEnvTest $ do
        _ <- defineVar "x" (IntVal 42)
        lookupVar "+"
      case result of
        Right (PrimFunc _) -> return ()
        _                  -> expectationFailure "Expected primitive function"
