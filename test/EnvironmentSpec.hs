module EnvironmentSpec (spec) where

import Test.Hspec
import Types
import Environment
import Control.Monad.Reader
import Control.Monad.Except
import Control.Monad (void)
import Builtins (primitives)

runEnvTest :: Eval a -> IO (Either String a)
runEnvTest eval = do
    env <- emptyEnv primitives
    runExceptT $ runReaderT eval env

spec :: Spec
spec = do
  describe "Environment" $ do
    it "defines and looks up variables" $ do
      result <- runEnvTest $ do
        _ <- defineVar "x" (IntVal 42)
        lookupVar "x"
      result `shouldBe` Right (IntVal 42)

    it "handles undefined variables" $ do
      result <- runEnvTest $ lookupVar "undefined"
      result `shouldBe` Left "Unbound variable: undefined"

    it "allows variable redefinition" $ do
      result <- runEnvTest $ do
        defineVar "x" (IntVal 42)
        defineVar "x" (IntVal 24)
        lookupVar "x"
      result `shouldBe` Right (IntVal 24)

    it "maintains separate bindings" $ do
      result <- runEnvTest $ do
        defineVar "x" (IntVal 1)
        defineVar "y" (IntVal 2)
        x <- lookupVar "x"
        y <- lookupVar "y"
        return (x, y)
      result `shouldBe` Right (IntVal 1, IntVal 2)
