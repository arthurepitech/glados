module Interpreter.ParserSpec (spec) where

import           Common.Types
import           Interpreter.Parser
import           Test.Hspec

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

    it "parses quoted expressions" $ do
      parseExpr "'(1 2 3)" `shouldBe`
        Right (SList [SSymbol "quote",
              SList [SInt 1, SInt 2, SInt 3]])

      parseExpr "'(1 \"hello\" #t 42)" `shouldBe`
        Right (SList [SSymbol "quote",
              SList [SInt 1, SString "hello", SBool True, SInt 42]])

      parseExpr "'()" `shouldBe`
        Right (SList [SSymbol "quote", SList []])

    it "parses list operations" $ do
      parseExpr "(cons 1 '())" `shouldBe`
        Right (SList [SSymbol "cons", SInt 1,
              SList [SSymbol "quote", SList []]])

      parseExpr "(car '(1 2 3))" `shouldBe`
        Right (SList [SSymbol "car",
              SList [SSymbol "quote",
                    SList [SInt 1, SInt 2, SInt 3]]])

      parseExpr "(null? '())" `shouldBe`
        Right (SList [SSymbol "null?",
              SList [SSymbol "quote", SList []]])

      parseExpr "(append '(1 2) '(3 4))" `shouldBe`
        Right (SList [SSymbol "append",
              SList [SSymbol "quote", SList [SInt 1, SInt 2]],
              SList [SSymbol "quote", SList [SInt 3, SInt 4]]])

      parseExpr "(length '(1 2 3))" `shouldBe`
        Right (SList [SSymbol "length",
              SList [SSymbol "quote",
                    SList [SInt 1, SInt 2, SInt 3]]])

  describe "Parser.parseProgram" $ do
    it "parses empty program" $ do
      parseProgram "" `shouldBe` Right []

    it "parses single expression" $ do
      parseProgram "42" `shouldBe` Right [SInt 42]

    it "parses multiple expressions" $ do
      parseProgram "(define x 1)\n(+ x 2)" `shouldBe`
        Right [SList [SSymbol "define", SSymbol "x", SInt 1],
               SList [SSymbol "+", SSymbol "x", SInt 2]]
