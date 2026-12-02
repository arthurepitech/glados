module Glados.Lisp.ReaderSpec (spec) where

import Glados.Lisp.Datum (Datum (..), dotted, list)
import Glados.Lisp.Printer (writeDatum)
import Glados.Lisp.Reader
import Glados.Test.Generators (genDatum)
import Test.Hspec
import Test.QuickCheck

readsAs :: String -> [Datum] -> Expectation
readsAs text expected = readAll text `shouldBe` Right expected

failsWith :: String -> String -> Expectation
failsWith text message = either (Just . describeReadError) (const Nothing) (readAll text) `shouldBe` Just message

spec :: Spec
spec = do
  describe "atoms" $ do
    it "reads signed integers in base 10, of any size" $
      "42 -7 +5 -0 007 123456789012345678901234567890" `readsAs` map DInt [42, -7, 5, 0, 7, 123456789012345678901234567890]
    it "reads #t and #f, also as #true, #false and in capitals" $
      "#t #f #true #false #T #F" `readsAs` map DBool [True, False, True, False, True, False]
    it "reads any other token as a symbol, including those Chez reads as symbols" $
      "foo + - ... -> 1+ a.b <=? eq?" `readsAs` map DSymbol ["foo", "+", "-", "...", "->", "1+", "a.b", "<=?", "eq?"]
    it "reads strings with Chez's escapes" $
      "\"a\\nb\\t\\\"q\\\"\\\\ \\x41;\\x;\"" `readsAs` [DString "a\nb\t\"q\"\\ A\0"]
    it "joins a line continued by a backslash in a string" $
      "\"one \\\n    two\"" `readsAs` [DString "one two"]
  describe "lists" $ do
    it "reads nested lists, the subject's examples among them" $
      "(( foo bar baz )\n (1 2 3) ()\n ((((1(2) 3) ) ) )\n )"
        `readsAs` [ list
                      [ list (map DSymbol ["foo", "bar", "baz"]),
                        list (map DInt [1, 2, 3]),
                        list [],
                        list [list [list [list [DInt 1, list [DInt 2], DInt 3]]]]
                      ]
                  ]
    it "reads brackets as parentheses" $
      "[1 (2 3)]" `readsAs` [list [DInt 1, list [DInt 2, DInt 3]]]
    it "reads dotted pairs and folds a list after the dot into the list" $ do
      "(1 . 2)" `readsAs` [dotted [DInt 1] (DInt 2)]
      "(1 . (2 3))" `readsAs` [list [DInt 1, DInt 2, DInt 3]]
    it "reads 'x as (quote x)" $
      "'(a 'b)" `readsAs` [list [DSymbol "quote", list [DSymbol "a", list [DSymbol "quote", DSymbol "b"]]]]
  describe "comments and blanks" $ do
    it "skips line comments, nested block comments and datum comments" $
      "; one\n1 #| a #| b |# c |# 2 #;(3 4) 5 ; end" `readsAs` map DInt [1, 2, 5]
    it "ends a token at #, so #t#f is two booleans" $
      "#t#f" `readsAs` [DBool True, DBool False]
    it "skips a closing parenthesis with nothing open, as Chez's read does" $
      ") 5 ] 6" `readsAs` map DInt [5, 6]
    it "reads one datum at a time, leaving the rest unread" $
      fmap (fmap snd) (readDatum "  (a) (b") `shouldBe` Right (Just " (b")
  describe "errors, in Chez's words" $ do
    it "reports an unfinished list, string, quote, comment or boolean" $ do
      "(1" `failsWith` "unexpected end-of-file reading list"
      "\"abc" `failsWith` "unexpected end-of-file reading string"
      "'" `failsWith` "unexpected end-of-file reading quote"
      "#|" `failsWith` "unexpected end-of-file reading block comment"
      "#;" `failsWith` "unexpected end-of-file reading s-expression comment"
      "#tr" `failsWith` "unexpected end-of-file reading boolean"
    it "reports mismatched closing characters" $ do
      "(1 2]" `failsWith` "parenthesized list terminated by bracket"
      "[1 2)" `failsWith` "bracketed list terminated by parenthesis"
    it "reports misplaced dots" $ do
      "( . 1)" `failsWith` "unexpected dot (.)"
      "(1 . )" `failsWith` "expected one item after dot (.)"
      "(1 . 2 3)" `failsWith` "more than one item found after dot (.)"
      "(1 . 2 . 3)" `failsWith` "unexpected dot"
      ". 1" `failsWith` "unexpected dot (.)"
    it "reports bad sharp signs, booleans and escapes" $ do
      "#z" `failsWith` "invalid sharp-sign prefix #z"
      "#tx" `failsWith` "invalid boolean #tx"
      "#t1" `failsWith` "invalid delimiter 1 for boolean"
      "#truex" `failsWith` "invalid delimiter x for boolean"
      "\"\\q\"" `failsWith` "invalid string character \\q"
      "\"\\x41\"" `failsWith` "invalid character \" in string hex escape"
      "\"\\xZZ;\"" `failsWith` "invalid character Z in string hex escape"
    it "refuses, by name, what Chez reads but GLaDOS does not evaluate" $ do
      "1.5" `failsWith` "the number 1.5 is not supported by GLaDOS"
      ".5" `failsWith` "the number .5 is not supported by GLaDOS"
      "1/2" `failsWith` "the number 1/2 is not supported by GLaDOS"
      "1e3" `failsWith` "the number 1e3 is not supported by GLaDOS"
      "+inf.0" `failsWith` "the number +inf.0 is not supported by GLaDOS"
      "#x10" `failsWith` "the number #x10 is not supported by GLaDOS"
      "#\\a" `failsWith` "a character #\\ is not supported by GLaDOS"
      "#(1)" `failsWith` "a vector #(...) is not supported by GLaDOS"
      "`a" `failsWith` "quasiquote (`) is not supported by GLaDOS"
      ",a" `failsWith` "unquote (,) is not supported by GLaDOS"
      "a|b" `failsWith` "the symbol a|b is not supported by GLaDOS"
      "#'a" `failsWith` "the syntax #' is not supported by GLaDOS"
      "#!eof" `failsWith` "#!eof is not supported by GLaDOS"
    it "reads an empty text as no datum" $
      readAll "  ; nothing\n" `shouldBe` Right []
  describe "round trip" $
    it "reads back what the printer writes" $
      forAll (sized (genDatum . min 4)) $ \d ->
        readAll (writeDatum d) === Right [d]
