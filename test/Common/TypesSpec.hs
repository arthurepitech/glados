module Common.TypesSpec (spec) where

import           Common.Types
import           Test.Hspec

spec :: Spec
spec = do
  describe "Types" $ do
    describe "Value type" $ do
      it "correctly identifies type names" $ do
        getType (IntVal 42) `shouldBe` "Integer"
        getType (BoolVal True) `shouldBe` "Boolean"
        getType (StringVal "test") `shouldBe` "String"
        getType (ListVal []) `shouldBe` "List"
        getType (SymbolVal "x") `shouldBe` "Symbol"
        getType NullVal `shouldBe` "Null"

    describe "TypeError" $ do
      it "formats type mismatch errors" $ do
        let err = TypeMismatch "Integer" "Boolean"
        show err `shouldBe` "Type error: expected Integer but got Boolean"
        
      it "formats unbound variable errors" $ do
        let err = UnboundVariable "x"
        show err `shouldBe` "Unbound variable: x"
