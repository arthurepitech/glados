module ParserSpec (spec) where

import Test.Hspec
import Parser
import Types

spec :: Spec
spec = do
  describe "Parser.parseExpr" $ do
    it "parses integers" $ do
      parseExpr "42" `shouldBe` Right (SInt 42)
      parseExpr "-15" `shouldBe` Right (SInt (-15))
      parseExpr "0" `shouldBe` Right (SInt 0)

    it "parses booleans" $ do
      parseExpr "#t" `shouldBe` Right (SBool True)
      parseExpr "#f" `shouldBe` Right (SBool False)

    it "parses strings" $ do
      parseExpr "\"hello\"" `shouldBe` Right (SString "hello")
      parseExpr "\"\"" `shouldBe` Right (SString "")

    it "parses symbols" $ do
      parseExpr "foo" `shouldBe` Right (SSymbol "foo")
      parseExpr "+" `shouldBe` Right (SSymbol "+")
      parseExpr "define" `shouldBe` Right (SSymbol "define")

    it "parses lists" $ do
      parseExpr "(+ 1 2)" `shouldBe` 
        Right (SList [SSymbol "+", SInt 1, SInt 2])
      parseExpr "(+ -1 2)" `shouldBe`
        Right (SList [SSymbol "+", SInt (-1), SInt 2])
      
    it "parses quoted expressions" $ do
      parseExpr "'42" `shouldBe` 
        Right (SList [SSymbol "quote", SInt 42])
      parseExpr "'(1 2 3)" `shouldBe`
        Right (SList [SSymbol "quote", 
              SList [SInt 1, SInt 2, SInt 3]])

  describe "Parser.parseProgram" $ do
    it "parses empty program" $ do
      parseProgram "" `shouldBe` Right []

    it "parses single expression" $ do
      parseProgram "42" `shouldBe` Right [SInt 42]

    it "parses multiple expressions" $ do
      parseProgram "(define x 1)\n(+ x 2)" `shouldBe`
        Right [SList [SSymbol "define", SSymbol "x", SInt 1],
               SList [SSymbol "+", SSymbol "x", SInt 2]]