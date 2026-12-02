module Glados.Lang.LexerSpec (spec) where

import Glados.Lang.Lexer (tokenize)
import Glados.Lang.Position (LangError (..), Pos (..))
import Glados.Lang.Token (Located (..), Token (..))
import Test.Hspec

tokens :: String -> Either String [Token]
tokens source = either (Left . errorMessage) (Right . map locToken) (tokenize source)

lexError :: String -> Either String (Int, Int, String)
lexError source = case tokenize source of
  Left (LangError _ (Pos line column) message) -> Right (line, column, message)
  Right _ -> Left "no error"

spec :: Spec
spec = do
  describe "tokens" $ do
    it "reads names, keywords, numbers, strings and operators" $
      tokens "def f(x): return x ** 2.5e1 + 'a\\n' != None"
        `shouldBe` Right
          [ TKeyword "def",
            TName "f",
            TLParen,
            TName "x",
            TRParen,
            TColon,
            TKeyword "return",
            TName "x",
            TOperator "**",
            TFloat 25.0,
            TOperator "+",
            TString "a\n",
            TOperator "!=",
            TKeyword "None",
            TNewline,
            TEnd
          ]
    it "reads the longest run of operator characters as one operator" $
      tokens "a <+> b == -c" `shouldBe` Right [TName "a", TOperator "<+>", TName "b", TOperator "==", TOperator "-", TName "c", TNewline, TEnd]
    it "reads = alone as assignment, and += and the like as augmented assignments" $
      tokens "x = 1\nx //= 2" `shouldBe` Right [TName "x", TAssign, TInt 1, TNewline, TName "x", TAugmented "//", TInt 2, TNewline, TEnd]
    it "rounds a decimal float once, exactly" $
      tokens "0.1 1e-5 123456789.123456789e-3" `shouldBe` Right [TFloat 0.1, TFloat 1.0e-5, TFloat 123456.789123456789, TNewline, TEnd]
  describe "layout" $ do
    it "turns indentation into INDENT and DEDENT" $
      tokens "if a:\n    b\n    if c:\n        d\ne"
        `shouldBe` Right
          [ TKeyword "if",
            TName "a",
            TColon,
            TNewline,
            TIndent,
            TName "b",
            TNewline,
            TKeyword "if",
            TName "c",
            TColon,
            TNewline,
            TIndent,
            TName "d",
            TNewline,
            TDedent,
            TDedent,
            TName "e",
            TNewline,
            TEnd
          ]
    it "ignores blank and comment lines" $
      tokens "a\n\n   # note\n\nb  # end\n" `shouldBe` Right [TName "a", TNewline, TName "b", TNewline, TEnd]
    it "continues a line inside brackets, after an operator, a comma, = or a keyword, and after a backslash" $ do
      tokens "f(1,\n  2)" `shouldBe` Right [TName "f", TLParen, TInt 1, TComma, TInt 2, TRParen, TNewline, TEnd]
      tokens "x = 1 +\n      2" `shouldBe` Right [TName "x", TAssign, TInt 1, TOperator "+", TInt 2, TNewline, TEnd]
      tokens "x =\n 3" `shouldBe` Right [TName "x", TAssign, TInt 3, TNewline, TEnd]
      tokens "a and\n b" `shouldBe` Right [TName "a", TKeyword "and", TName "b", TNewline, TEnd]
      tokens "x = 1 \\\n  + 2" `shouldBe` Right [TName "x", TAssign, TInt 1, TOperator "+", TInt 2, TNewline, TEnd]
    it "ends a fixity declaration at the end of its line, though it ends with an operator" $
      tokens "infixl 6 <+>\nx" `shouldBe` Right [TKeyword "infixl", TInt 6, TOperator "<+>", TNewline, TName "x", TNewline, TEnd]
    it "does not continue after return, pass, break, continue or a literal keyword" $
      tokens "return\nx" `shouldBe` Right [TKeyword "return", TNewline, TName "x", TNewline, TEnd]
  describe "errors" $ do
    it "refuses tabs in indentation" $ lexError "if a:\n\tb" `shouldBe` Right (2, 1, "tabs are not allowed in indentation: indent with spaces")
    it "refuses an indentation that matches no block" $ lexError "if a:\n    b\n  c" `shouldBe` Right (3, 3, "this line's indentation matches no enclosing block")
    it "refuses an indented first line" $ lexError "  x" `shouldBe` Right (1, 3, "unexpected indentation at the start of the program")
    it "reports unclosed strings and brackets, and stray closers" $ do
      lexError "x = 'abc" `shouldBe` Right (1, 5, "this string is not closed on its line")
      lexError "f(1, [2)" `shouldBe` Right (1, 8, ") does not close the [ opened at line 1, column 6")
      lexError "f(1" `shouldBe` Right (1, 2, "this ( is never closed")
      lexError "x)" `shouldBe` Right (1, 2, "unexpected ): nothing is open")
    it "reports unknown characters and escapes" $ do
      lexError "x = `" `shouldBe` Right (1, 5, "unexpected character '`'")
      lexError "'\\q'" `shouldBe` Right (1, 1, "unknown escape \\q in this string")
