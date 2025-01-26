module Glados.Lang.ParserSpec (spec) where

import Control.Monad (void)
import Glados.Lang.Parser (parseExpression, parseProgram)
import Glados.Lang.Position (LangError (..), Pos (..), noPos)
import Glados.Lang.Pretty (prettyExpr, prettyProgram)
import Glados.Lang.Syntax
import Glados.Test.Generators (genProgramTree)
import Test.Hspec
import Test.QuickCheck

program :: String -> Either String Program
program source = either (Left . errorMessage) (Right . forgetPositions) (parseProgram source)

-- | How an expression groups, shown with every parenthesis.
grouping :: String -> Either String String
grouping source = either (Left . errorMessage) (Right . bracket) (parseExpression source)
  where
    bracket e = case e of
      EBinary _ op a b -> "(" <> bracket a <> " " <> binOpSymbol op <> " " <> bracket b <> ")"
      EUnary _ Neg a -> "(-" <> bracket a <> ")"
      EUnary _ Not a -> "(not " <> bracket a <> ")"
      EAnd _ a b -> "(" <> bracket a <> " and " <> bracket b <> ")"
      EOr _ a b -> "(" <> bracket a <> " or " <> bracket b <> ")"
      _ -> prettyExpr e

parseError :: String -> Either String (Int, Int, String)
parseError source = case parseProgram source of
  Left (LangError _ (Pos line column) message) -> Right (line, column, message)
  Right _ -> Left "no error"

spec :: Spec
spec = do
  describe "priorities" $ do
    it "follows Python's priorities and groupings" $ do
      grouping "1 + 2 * 3 - 4" `shouldBe` Right "((1 + (2 * 3)) - 4)"
      grouping "2 ** 3 ** 2" `shouldBe` Right "(2 ** (3 ** 2))"
      grouping "-2 ** 2" `shouldBe` Right "(-(2 ** 2))"
      grouping "-x * y" `shouldBe` Right "((-x) * y)"
      grouping "a * -b" `shouldBe` Right "(a * (-b))"
      grouping "2 ** -1" `shouldBe` Right "(2 ** (-1))"
      grouping "not a == b and c or d" `shouldBe` Right "(((not (a == b)) and c) or d)"
      grouping "a or b or c" `shouldBe` Right "(a or (b or c))"
      grouping "a // b % c / d" `shouldBe` Right "(((a // b) % c) / d)"
    it "refuses chained comparisons" $
      void (parseProgram "a < b < c") `shouldSatisfy` either ((== "< and < do not chain: add parentheses") . errorMessage) (const False)
  describe "operators the program defines" $ do
    it "groups them by their declared fixity, wherever the declaration is" $
      program "x = 1 <+> 2 * 3 <+> 4\ninfixl 7 <+>\ndef (<+>)(a, b):\n    return a"
        `shouldBe` Right
          [ SAssign noPos "x" (call "<+>" (EBinary noPos Mul (call "<+>" (int 1) (int 2)) (int 3)) (int 4)),
            SFixity noPos AssocLeft 7 ["<+>"],
            SDef noPos "<+>" ["a", "b"] [SReturn noPos (Just (EVar noPos "a"))]
          ]
    it "gives an undeclared operator infixl 9" $
      program "def (?)(a, b):\n    return a\nx = 1 + 2 ? 3"
        `shouldBe` Right
          [ SDef noPos "?" ["a", "b"] [SReturn noPos (Just (EVar noPos "a"))],
            SAssign noPos "x" (EBinary noPos Add (int 1) (call "?" (int 2) (int 3)))
          ]
    it "refuses mixing operators of one precedence that group differently" $
      parseError "infixr 6 <+>\ndef (<+>)(a, b):\n    return a\nx = 1 + 2 <+> 3"
        `shouldBe` Right (4, 11, "cannot mix + and <+> without parentheses: they have the same precedence and group differently")
    it "refuses unknown operators, and redefining built-in ones" $ do
      parseError "x = 1 <> 2" `shouldBe` Right (1, 7, "unknown operator <>: define it with def (<>)(a, b)")
      parseError "x = 1 +- 2" `shouldBe` Right (1, 7, "unknown operator +-: operators are read greedily, so separate them with spaces")
      parseError "x = 1\nx==-1" `shouldBe` Right (2, 2, "unknown operator ==-: operators are read greedily, so separate them with spaces")
      parseError "def (+)(a, b):\n    return a" `shouldBe` Right (1, 6, "the built-in operator + cannot be redefined")
      parseError "infixl 6 +" `shouldBe` Right (1, 10, "the priority of the built-in operator + cannot change")
      parseError "infixl 10 <+>" `shouldBe` Right (1, 8, "a precedence goes from 0 to 9")
      parseError "def (<+>)(a):\n    return a" `shouldBe` Right (1, 6, "the operator <+> must take two parameters")
  describe "syntactic sugar gives the same tree" $ do
    it "elif is an if in the else" $
      program "if a:\n    x = 1\nelif b:\n    x = 2\nelse:\n    x = 3"
        `shouldBe` program "if a:\n    x = 1\nelse:\n    if b:\n        x = 2\n    else:\n        x = 3"
    it "x += e is x = x + e, and xs[i] *= e is xs[i] = xs[i] * e" $ do
      program "x += 2 * y" `shouldBe` program "x = x + (2 * y)"
      program "xs[i] *= 2" `shouldBe` program "xs[i] = xs[i] * 2"
    it "a <+> b is the call (<+>)(a, b)" $
      program "infixl 6 <+>\ny = a <+> b" `shouldBe` program "infixl 6 <+>\ny = (<+>)(a, b)"
  describe "statements" $ do
    it "reads one-line blocks, slices, lambdas and conditional expressions" $
      program "if x: return\nys = xs[1:] + xs[:2]\nf = lambda a, b: a if a > b else b"
        `shouldBe` Right
          [ SIf noPos (EVar noPos "x") [SReturn noPos Nothing] [],
            SAssign noPos "ys" (EBinary noPos Add (ESlice noPos (EVar noPos "xs") (Just (int 1)) Nothing) (ESlice noPos (EVar noPos "xs") Nothing (Just (int 2)))),
            SAssign noPos "f" (ELambda noPos ["a", "b"] (ECond noPos (EBinary noPos Gt (EVar noPos "a") (EVar noPos "b")) (EVar noPos "a") (EVar noPos "b")))
          ]
    it "points at what is wrong" $ do
      parseError "x = (1 + )" `shouldBe` Right (1, 10, "expected an expression, found )")
      parseError "if x\n    y" `shouldBe` Right (1, 4, "expected :, found the end of the line")
      parseError "def f(a, a):\n    pass" `shouldBe` Right (1, 10, "the parameter a appears twice")
      parseError "1 = x" `shouldBe` Right (1, 1, "only a name or an element of a list can be assigned")
      parseError "x\n    y" `shouldBe` Right (2, 5, "unexpected indentation")
      parseError "if x:\ny" `shouldBe` Right (2, 1, "expected an indented block, found the name y")
  describe "the pretty printer" $ do
    it "prints what parses back to the same tree" $
      forAll genProgramTree $ \tree ->
        let text = prettyProgram tree
         in counterexample text (fmap forgetPositions (parseProgram text) === Right tree)
    it "prints a program it has parsed unchanged" $
      forAll genProgramTree $ \tree ->
        let text = prettyProgram tree
         in fmap prettyProgram (parseProgram text) === Right text
  where
    int = ELit noPos . LInt
    call op a b = ECall noPos (EVar noPos op) [a, b]
