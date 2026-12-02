module Glados.Lang.DescribeSpec (spec) where

import Data.List (isInfixOf)
import Glados.Bytecode.Compiler (compileProgram)
import Glados.Bytecode.Instruction
import Glados.Bytecode.Listing (instructionText, listing)
import Glados.Common.Json (renderJson)
import Glados.Lang.Describe
import Glados.Lang.Lexer (tokenize)
import Glados.Lang.Parser (parseProgram)
import Glados.Lang.Syntax (BinOp (..), UnOp (..))
import Glados.Lang.Token (Token (..), describeToken)
import Test.Hspec

-- | A program with every statement, every expression and every literal.
everything :: String
everything =
  unlines
    [ "infixl 6 <+>",
      "def (<+>)(a, b):",
      "    return a",
      "def f(a, b):",
      "    total = 0",
      "    def inner(k):",
      "        return k + a + inner(k)",
      "    for x in [1, 2.5, 's', True, None]:",
      "        if x == 1:",
      "            continue",
      "        elif x != 2:",
      "            break",
      "        else:",
      "            pass",
      "    while not (a and b or a):",
      "        total += 1",
      "    xs = [a, b]",
      "    xs[0] = xs[1:] + xs[:1] + xs[:]",
      "    g = lambda u: -u if u < 0 else u",
      "    return f(a <+> b, inner)",
      "print(f(1, 2)[0])"
    ]

spec :: Spec
spec = do
  describe "the syntax tree as text" $
    it "names every kind of node, with its place" $
      case parseProgram everything of
        Left err -> expectationFailure (show err)
        Right program -> do
          let text = treeText program
          mapM_
            (\label -> (label, label `isInfixOf` text) `shouldBe` (label, True))
            [ "infixl 6 <+>",
              "def <+>(a, b)",
              "def f(a, b)",
              "assign total",
              "for x",
              "if",
              "then",
              "else",
              "continue",
              "break",
              "pass",
              "while",
              "not",
              "and",
              "or",
              "assign an element of xs",
              "slice",
              "from",
              "to the end",
              "from the end",
              "lambda (u)",
              "conditional",
              "negate",
              "binary <",
              "call",
              "index",
              "list",
              "int 1",
              "float 2.5",
              "str \"s\"",
              "True",
              "None",
              "return",
              "@1:1"
            ]
          renderJson (treeJson program) `shouldContain` "\"label\":\"program\""
  describe "the tokens as text" $
    it "gives each token its kind" $
      case tokenize "x = [1, 2.5, 's']\nif x:\n    x += -1\n" of
        Left err -> expectationFailure (show err)
        Right tokens -> do
          let kinds = map (words . drop 8 . tokenText) tokens
          mapM_ (\kind -> (kind, any ((== Just kind) . headMaybe) kinds) `shouldBe` (kind, True)) ["name", "assign", "bracket", "int", "comma", "float", "string", "newline", "keyword", "colon", "indent", "operator", "dedent", "end"]
          map (renderJson . tokenJson) (take 1 tokens) `shouldBe` ["{\"line\":1,\"column\":1,\"kind\":\"name\",\"text\":\"x\"}"]
  describe "the bytecode" $ do
    it "lists every instruction the compiler emits" $
      case parseProgram everything >>= compileProgram "e.gld" of
        Left err -> expectationFailure (show err)
        Right bytecode -> do
          let text = listing bytecode
          mapM_
            (\op -> (op, op `isInfixOf` text) `shouldBe` (op, True))
            [ "PUSH_CONST",
              "PUSH_NONE",
              "PUSH_BOOL True",
              "LOAD_LOCAL",
              "STORE_LOCAL",
              "LOAD_CAPTURE",
              "LOAD_SELF",
              "LOAD_GLOBAL",
              "STORE_GLOBAL",
              "MAKE_CLOSURE",
              "MAKE_LIST",
              "CALL",
              "TAIL_CALL",
              "RETURN",
              "JUMP ",
              "JUMP_IF_FALSE",
              "JUMP_IF_TRUE",
              "CHECK_BOOL",
              "UNARY NOT",
              "UNARY NEG",
              "BINARY +",
              "INDEX",
              "SLICE lower",
              "SLICE upper",
              "SET_INDEX",
              "ELEMENTS",
              "FOR_NEXT",
              "POP",
              "captures: a",
              "; \"s\"",
              "; 2.5"
            ]
          renderJson (bytecodeJson bytecode) `shouldContain` "\"name\":\"<main>\""
    it "writes each instruction with its operands" $
      map instructionText [MakeClosure 2 [FromLocal 0, FromCapture 1, FromSelf], JumpIfTrue ForOr 7, Slice False False, Unary Neg, Binary FloorDiv, ForNext 1 2 9]
        `shouldBe` ["MAKE_CLOSURE 2 local:0 capture:1 self", "JUMP_IF_TRUE 7", "SLICE", "UNARY NEG", "BINARY //", "FOR_NEXT 1 2 9"]
  describe "tokens in error messages"
    $ it "names each token"
    $ map describeToken [TName "x", TKeyword "def", TInt 3, TFloat 1, TString "s", TOperator "+", TAssign, TAugmented "+", TLParen, TRParen, TLBracket, TRBracket, TComma, TColon, TNewline, TIndent, TDedent, TEnd]
      `shouldBe` ["the name x", "the keyword def", "the number 3", "a number", "a string", "the operator +", "=", "+=", "(", ")", "[", "]", ",", ":", "the end of the line", "an indented block", "the end of the block", "the end of the program"]
  where
    headMaybe xs = case xs of
      x : _ -> Just x
      [] -> Nothing
