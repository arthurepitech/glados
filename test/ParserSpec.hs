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

    it "parses booleans" $ do
      parseExpr "#t" `shouldBe` Right (SBool True)
      parseExpr "#f" `shouldBe` Right (SBool False)

    it "parses symbols" $ do
      parseExpr "foo" `shouldBe` Right (SSymbol "foo")
      parseExpr "+" `shouldBe` Right (SSymbol "+")
      parseExpr "define" `shouldBe` Right (SSymbol "define")

    it "parses lists" $ do
      parseExpr "(+ 1 2)" `shouldBe` 
        Right (SList [SSymbol "+", SInt 1, SInt 2])
      
    it "parses nested lists" $ do
      parseExpr "(define x (+ 1 2))" `shouldBe`
        Right (SList [SSymbol "define", SSymbol "x", 
              SList [SSymbol "+", SInt 1, SInt 2]])

    it "parses lambda expressions" $ do
      parseExpr "(lambda (x) (+ x 1))" `shouldBe`
        Right (SList [SSymbol "lambda", 
              SList [SSymbol "x"],
              SList [SSymbol "+", SSymbol "x", SInt 1]])

  describe "Parser.parseProgram" $ do
    it "parses multiple expressions" $ do
      parseProgram "(define x 1)\n(+ x 2)" `shouldBe`
        Right [SList [SSymbol "define", SSymbol "x", SInt 1],
               SList [SSymbol "+", SSymbol "x", SInt 2]]