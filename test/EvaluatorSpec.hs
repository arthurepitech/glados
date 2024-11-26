module EvaluatorSpec (spec) where

import Test.Hspec
import Types
import Evaluator
import Control.Monad.Reader
import Control.Monad.Except
import Data.IORef
import qualified Data.Map as Map
import Builtins (primitives)

runEval :: Eval Value -> IO (Either String Value)
runEval eval = do
    env <- newIORef $ Map.fromList primitives
    runExceptT $ runReaderT eval env

spec :: Spec
spec = do
  describe "Evaluator.eval" $ do
    it "evaluates numbers" $ do
      result <- runEval $ eval (Number 42)
      result `shouldBe` Right (IntVal 42)

    it "evaluates booleans" $ do
      result <- runEval $ eval (Boolean True)
      result `shouldBe` Right (BoolVal True)

    it "evaluates basic arithmetic" $ do
      result <- runEval $ eval (Call (Symbol "+") [Number 1, Number 2])
      result `shouldBe` Right (IntVal 3)

    it "evaluates comparisons" $ do
      result <- runEval $ eval (Call (Symbol "<") [Number 1, Number 2])
      result `shouldBe` Right (BoolVal True)

    it "evaluates if expressions" $ do
      result <- runEval $ eval (If (Boolean True) (Number 1) (Number 2))
      result `shouldBe` Right (IntVal 1)

    it "evaluates lambda expressions" $ do
      result <- runEval $ eval (Lambda ["x"] (Symbol "x"))
      case result of
        Right (FuncVal _ _ _) -> return ()
        _ -> expectationFailure "Expected a function value"

    it "evaluates function calls" $ do
      let program = do
            func <- eval (Lambda ["x"] (Call (Symbol "+") [Symbol "x", Number 1]))
            eval (Call func [Number 2])
      result <- runEval program
      result `shouldBe` Right (IntVal 3)