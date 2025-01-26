module Glados.Lang.ValueSpec (spec) where

import Data.Sequence qualified as Seq
import Glados.Lang.Lexer (tokenize)
import Glados.Lang.Pretty (floatLiteral)
import Glados.Lang.Syntax (BinOp (..), UnOp (..))
import Glados.Lang.Token (Located (..), Token (..))
import Glados.Lang.Value
import Glados.Test.Generators (genFiniteDouble)
import Test.Hspec
import Test.QuickCheck hiding (elements)

type V = Value ()

shown :: Either String V -> Either String String
shown = fmap (repr (const "f"))

int :: Integer -> V
int = VInt

list :: [V] -> V
list = VList . Seq.fromList

builtin :: Builtin -> [V] -> Either String (String, String, String)
builtin b args = fmap (\(v, out, rest) -> (repr (const "f") v, out, rest)) (callBuiltin (const "f") b args "line one\nline two\n")

spec :: Spec
spec = do
  describe "arithmetic" $ do
    it "keeps integers exact and floors // and % as Python does" $ do
      shown (binary Mul (int (2 ^ (70 :: Int))) (int 3)) `shouldBe` Right "3541774862152233910272"
      shown (binary FloorDiv (int (-7)) (int 2)) `shouldBe` Right "-4"
      shown (binary Mod (int 7) (int (-3))) `shouldBe` Right "-2"
      shown (binary Mod (VFloat (-10.5)) (int 3)) `shouldBe` Right "1.5"
      shown (binary FloorDiv (VFloat 10.5) (int 3)) `shouldBe` Right "3.0"
      shown (binary Div (int 1) (int 3)) `shouldBe` Right "0.3333333333333333"
      shown (binary Pow (int 2) (int (-1))) `shouldBe` Right "0.5"
    it "refuses dividing by zero, any way" $
      mapM_ (\op -> shown (binary op (int 1) (int 0)) `shouldBe` Left "division by zero") [Div, FloorDiv, Mod]
    it "concatenates and repeats strings and lists" $ do
      shown (binary Add (VStr "ab") (VStr "c")) `shouldBe` Right "'abc'"
      shown (binary Mul (int 2) (list [int 1])) `shouldBe` Right "[1, 1]"
      shown (binary Mul (VStr "ab") (int (-1))) `shouldBe` Right "''"
      shown (binary Mul (VStr "ab") (int 100000000)) `shouldBe` Left "the result of * would be too large"
    it "names both types when an operator does not apply" $ do
      shown (binary Add (int 1) (VStr "a")) `shouldBe` Left "unsupported operand types for +: int and str"
      shown (binary Add (VBool True) (int 1)) `shouldBe` Left "unsupported operand types for +: bool and int"
      shown (unary Neg (VStr "a")) `shouldBe` Left "bad operand type for unary -: str"
      shown (unary Not (int 1)) `shouldBe` Left "not needs a bool, not an int"
    it "refuses results too large to compute" $ do
      shown (binary Pow (int 10) (int 100000000)) `shouldBe` Left "the result of ** would be too large"
      shown (binary Pow (int 0) (int (-1))) `shouldBe` Left "zero cannot be raised to a negative power"
      shown (binary Pow (VFloat (-8)) (VFloat 0.5)) `shouldBe` Left "a negative number cannot be raised to a fractional power"
  describe "comparisons" $ do
    it "compares an int and a float exactly" $ do
      shown (binary Eq (int 1) (VFloat 1.0)) `shouldBe` Right "True"
      shown (binary Eq (int (2 ^ (53 :: Int) + 1)) (VFloat (2 ^ (53 :: Int)))) `shouldBe` Right "False"
      shown (binary Lt (int 1) (VFloat (1 / 0))) `shouldBe` Right "True"
    it "orders strings and lists, and says when values cannot be ordered" $ do
      shown (binary Lt (VStr "abc") (VStr "abd")) `shouldBe` Right "True"
      shown (binary Lt (list [int 1, int 2]) (list [int 1, int 2, int 0])) `shouldBe` Right "True"
      shown (binary Lt (int 1) (VStr "a")) `shouldBe` Left "'<' is not supported between an int and a str"
    it "treats values of different types as different, and functions as not comparable" $ do
      shown (binary Eq (int 1) (VStr "1")) `shouldBe` Right "False"
      shown (binary Eq (VFun ()) (VFun ())) `shouldBe` Left "functions cannot be compared"
    it "makes every comparison with NaN false, but !=" $
      mapM_ (\(op, expected) -> shown (binary op (VFloat (0 / 0)) (int 1)) `shouldBe` Right expected) [(Lt, "False"), (Le, "False"), (Gt, "False"), (Ge, "False"), (Eq, "False"), (Ne, "True")]
  describe "indexes and slices" $ do
    it "counts negative indexes from the end" $ do
      shown (index (list [int 1, int 2, int 3]) (int (-1))) `shouldBe` Right "3"
      shown (index (VStr "abc") (int 1)) `shouldBe` Right "'b'"
      shown (index (list [int 1]) (int 1)) `shouldBe` Left "index 1 is out of range for a list of length 1"
    it "slices like Python, on lists and strings" $ property $ \(xs :: [Int]) lo hi ->
      let python a = if a < 0 then max 0 (length xs + a) else min (length xs) a
          expected = take (python hi - python lo) (drop (python lo) xs)
       in shown (slice (list (map (int . toInteger) xs)) (Just (int (toInteger lo))) (Just (int (toInteger hi)))) === shown (Right (list (map (int . toInteger) expected)))
    it "replaces one element of a list, and refuses to change a string" $ do
      shown (setIndex (list [int 1, int 2]) (int 0) (VStr "x")) `shouldBe` Right "['x', 2]"
      shown (setIndex (VStr "ab") (int 0) (VStr "x")) `shouldBe` Left "a string cannot be changed: build a new one"
  describe "printing" $ do
    it "writes floats as Python's repr" $
      map floatLiteral [1.0, 0.1, 1e16, 1.5e-7, 123456.789, 1e-4, 0.0, -0.0, 1 / 0, 2.5e300] `shouldBe` ["1.0", "0.1", "1e+16", "1.5e-07", "123456.789", "0.0001", "0.0", "-0.0", "inf", "2.5e+300"]
    it "writes a float that the lexer reads back to the same float" $
      forAll genFiniteDouble $ \d ->
        d >= 0 ==> fmap (map locToken) (tokenize (floatLiteral d)) === Right [TFloat d, TNewline, TEnd]
    it "quotes strings in lists as Python does" $
      repr (const "f") (list [VStr "it's", VStr "a\nb", VNone, VBool True]) `shouldBe` "[\"it's\", 'a\\nb', None, True]"
  describe "builtins" $ do
    it "prints its arguments separated by spaces" $ builtin BPrint [int 1, VStr "a"] `shouldBe` Right ("None", "1 a\n", "line one\nline two\n")
    it "reads a line of input, the prompt printed first" $ builtin BInput [VStr "? "] `shouldBe` Right ("'line one'", "? ", "line two\n")
    it "converts with int and float, read by hand" $ do
      builtin BInt [VStr "  -42 "] `shouldBe` Right ("-42", "", "line one\nline two\n")
      builtin BInt [VFloat (-2.7)] `shouldBe` Right ("-2", "", "line one\nline two\n")
      builtin BInt [VStr "4.2"] `shouldBe` Left "invalid literal for int(): \"4.2\""
      builtin BFloat [VStr "1e3"] `shouldBe` Right ("1000.0", "", "line one\nline two\n")
      builtin BFloat [VStr ".5"] `shouldBe` Right ("0.5", "", "line one\nline two\n")
      builtin BFloat [VStr "-inf"] `shouldBe` Right ("-inf", "", "line one\nline two\n")
      builtin BFloat [VStr "abc"] `shouldBe` Left "could not convert string to float: \"abc\""
    it "builds ranges and finds extremes" $ do
      builtin BRange [int 5, int 0, int (-2)] `shouldBe` Right ("[5, 3, 1]", "", "line one\nline two\n")
      builtin BRange [int 1, int 2, int 0] `shouldBe` Left "range() step must not be zero"
      builtin BMax [list [int 3, int 9, int 2]] `shouldBe` Right ("9", "", "line one\nline two\n")
      builtin BMin [int 3, VFloat 1.5] `shouldBe` Right ("1.5", "", "line one\nline two\n")
    it "says how many arguments a builtin takes" $ do
      builtin BLen [] `shouldBe` Left "len() takes 1 argument (0 given)"
      builtin BRange [] `shouldBe` Left "range() takes 1 to 3 arguments (0 given)"
      builtin (BOperator Add) [int 1] `shouldBe` Left "(+) takes 2 arguments (1 given)"
      arityMessage "f" (0, Nothing) 2 `shouldBe` "f() takes at least 0 arguments (2 given)"
    it "refuses arguments of the wrong type, naming it" $ do
      builtin BLen [int 1] `shouldBe` Left "an int has no length"
      builtin BAbs [VStr "a"] `shouldBe` Left "abs() needs a number, not a str"
      builtin BInt [VBool True] `shouldBe` Left "int() needs a number or a string, not a bool"
      builtin BFloat [VNone] `shouldBe` Left "float() needs a number or a string, not a NoneType"
      builtin BInt [VFloat (1 / 0)] `shouldBe` Left "cannot convert inf to an int"
      builtin BRange [VFloat 1] `shouldBe` Left "range() needs ints, not a float"
      builtin BMin [list []] `shouldBe` Left "min() of an empty list"
      builtin BMax [int 1, VStr "a"] `shouldBe` Left "'>' is not supported between a str and an int"
      builtin BInput [] `shouldSatisfy` either (const False) (const True)
      either Just (const Nothing) (callBuiltin (const "f") BInput ([] :: [V]) "") `shouldBe` Just "input(): end of input"
    it "converts the rest as Python does" $ do
      builtin BStr [list [VStr "a", VFloat 0.5]] `shouldBe` Right ("\"['a', 0.5]\"", "", "line one\nline two\n")
      builtin BRange [int 3] `shouldBe` Right ("[0, 1, 2]", "", "line one\nline two\n")
      builtin BRange [int 2, int 5] `shouldBe` Right ("[2, 3, 4]", "", "line one\nline two\n")
      builtin BRange [int 5, int 2] `shouldBe` Right ("[]", "", "line one\nline two\n")
      builtin BAbs [int (-3)] `shouldBe` Right ("3", "", "line one\nline two\n")
      builtin BLen [VStr "abc"] `shouldBe` Right ("3", "", "line one\nline two\n")
      builtin BFloat [int 2] `shouldBe` Right ("2.0", "", "line one\nline two\n")
      builtin BFloat [VStr "nan"] `shouldBe` Right ("nan", "", "line one\nline two\n")
      builtin BFloat [VStr "1e999"] `shouldBe` Right ("inf", "", "line one\nline two\n")
      builtin BFloat [VStr "-0"] `shouldBe` Right ("-0.0", "", "line one\nline two\n")
      builtin BInt [VStr "+7"] `shouldBe` Right ("7", "", "line one\nline two\n")
      builtin BInt [VStr ""] `shouldBe` Left "invalid literal for int(): \"\""
      builtin BFloat [VStr "1e"] `shouldBe` Left "could not convert string to float: \"1e\""
  describe "the rest of the operations" $ do
    it "mixes ints and floats" $ do
      shown (binary Add (int 1) (VFloat 0.5)) `shouldBe` Right "1.5"
      shown (binary Sub (VFloat 1) (int 3)) `shouldBe` Right "-2.0"
      shown (binary Pow (VFloat 2) (int 3)) `shouldBe` Right "8.0"
      shown (binary Pow (int 2) (VFloat 0.5)) `shouldBe` Right "1.4142135623730951"
      shown (binary Pow (int (-2)) (int 3)) `shouldBe` Right "-8"
      shown (binary Mod (VFloat 5) (VFloat (1 / 0))) `shouldBe` Right "5.0"
      shown (binary FloorDiv (VFloat (1 / 0)) (int 2)) `shouldBe` Right "nan"
      shown (binary Add (int (10 ^ (400 :: Int))) (VFloat 1)) `shouldBe` Left "integer too large to convert to float"
      shown (binary Div (VStr "a") (int 1)) `shouldBe` Left "unsupported operand types for /: str and int"
      shown (binary Pow (VStr "a") (int 1)) `shouldBe` Left "unsupported operand types for **: str and int"
    it "compares more" $ do
      shown (binary Ge (list [int 1]) (list [int 1])) `shouldBe` Right "True"
      shown (binary Gt (VFloat 2) (int 1)) `shouldBe` Right "True"
      shown (binary Le (int 2) (VFloat (0 / 0))) `shouldBe` Right "False"
      shown (binary Ne (list [int 1, VStr "a"]) (list [int 1, VStr "b"])) `shouldBe` Right "True"
      shown (binary Eq (list [VFun ()]) (list [VFun ()])) `shouldBe` Left "functions cannot be compared"
      shown (binary Eq VNone VNone) `shouldBe` Right "True"
    it "refuses what cannot be indexed, sliced or assigned" $ do
      shown (index (int 1) (int 0)) `shouldBe` Left "an int cannot be indexed"
      shown (index (list []) (VStr "a")) `shouldBe` Left "an index must be an int, not a str"
      shown (index (VStr "ab") (int (-3))) `shouldBe` Left "index -3 is out of range for a string of length 2"
      shown (slice (int 1) Nothing Nothing) `shouldBe` Left "an int cannot be sliced"
      shown (slice (VStr "abc") (Just VNone) (Just (int (-1)))) `shouldBe` Right "'ab'"
      shown (slice (list []) (Just (VFloat 1)) Nothing) `shouldBe` Left "a slice bound must be an int, not a float"
      shown (setIndex (list [int 1]) (int 5) VNone) `shouldBe` Left "index 5 is out of range for a list of length 1"
      shown (setIndex (list [int 1]) VNone VNone) `shouldBe` Left "an index must be an int, not a NoneType"
      shown (setIndex (int 1) (int 0) VNone) `shouldBe` Left "an int has no elements to assign"
      fmap (map (repr (const "f"))) (elements (VStr "ab")) `shouldBe` Right ["'a'", "'b'"]
      fmap length (elements (int 1)) `shouldBe` Left "a for loop needs a list or a string, not an int"
    it "shows functions and builtins" $
      map (repr (const "f")) [VFun (), VBuiltin BPrint, VBuiltin (BOperator Add), VStr "it's \"x\"\t\0\\"] `shouldBe` ["<function f>", "<built-in function print>", "<built-in operator +>", "'it\\'s \"x\"\\t\\x00\\\\'"]
