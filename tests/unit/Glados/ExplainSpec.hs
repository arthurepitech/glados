module Glados.ExplainSpec (spec) where

import Control.Monad (void)
import Data.List (find)
import Glados.Common.Json (Json (..), renderJson)
import Glados.Explain (explain, traceLimit)
import Test.Hspec

field :: String -> Json -> Maybe Json
field name json = case json of
  JObject fields -> lookup name fields
  _ -> Nothing

steps :: Json -> [Json]
steps json = case field "trace" json >>= field "steps" of
  Just (JArray xs) -> xs
  _ -> []

-- | The first step about to run this instruction.
stepAt :: String -> Json -> Maybe Json
stepAt instruction = find ((== Just (JString instruction)) . field "instruction") . steps

strings :: [String] -> Json
strings = JArray . map JString

-- | A function whose call the trace goes through.
adder :: String
adder = "def add(a, b):\n    total = a + b\n    return total\nprint(add(40, 2))\n"

spec :: Spec
spec = do
  describe "JSON"
    $ it "escapes what JSON needs escaped"
    $ renderJson (JObject [("a\"", JArray [JString "x\n\t\\\1", JInt (-3), JBool True, JNull])]) `shouldBe` "{\"a\\\"\":[\"x\\n\\t\\\\\\u0001\",-3,true,null]}"
  describe "the explanation of a program" $ do
    it "has the tokens, the tree, the bytecode and every step of the run" $ do
      let json = explain "p.gld" "x = 1 + 2\nprint(x)\n" ""
      void (field "tokens" json) `shouldBe` Just ()
      field "error" json `shouldBe` Just JNull
      field "tree" json `shouldSatisfy` maybe False (/= JNull)
      field "bytecode" json `shouldSatisfy` maybe False (/= JNull)
      (field "trace" json >>= field "complete") `shouldBe` Just (JBool True)
      concatMap (\s -> case field "printed" s of Just (JString p) -> p; _ -> "") (steps json) `shouldBe` "3\n"
    it "stops the trace at its limit and says so" $ do
      let json = explain "p.gld" "while True:\n    pass\n" ""
      length (steps json) `shouldBe` traceLimit
      (field "trace" json >>= field "complete") `shouldBe` Just (JBool False)
    it "reports the first error, with what the stages before it produced" $ do
      let json = explain "p.gld" "x = (1 +\n" ""
      (field "error" json >>= field "stage") `shouldBe` Just (JString "syntax")
      field "tree" json `shouldBe` Just JNull
    it "stops at a lexical error with no token, and says where it is" $ do
      let json = explain "p.gld" "x = \"open\n" ""
      field "tokens" json `shouldBe` Just (JArray [])
      field "error" json `shouldBe` Just (JObject [("stage", JString "syntax"), ("line", JInt 1), ("column", JInt 5), ("message", JString "this string is not closed on its line"), ("text", JString "p.gld:1:5: syntax error: this string is not closed on its line")])
    it "stops at an error of the compiler with the tokens and the tree, before any bytecode" $ do
      let json = explain "p.gld" "return 1\n" ""
      field "tokens" json `shouldSatisfy` \case
        Just (JArray tokens) -> not (null tokens)
        _ -> False
      field "tree" json `shouldSatisfy` maybe False (/= JNull)
      field "bytecode" json `shouldBe` Just JNull
      field "trace" json `shouldBe` Just JNull
      (field "error" json >>= field "stage") `shouldBe` Just (JString "compile")
      (field "error" json >>= field "text") `shouldBe` Just (JString "p.gld:1:1: error: return outside a function")
    it "shows a call: the frames innermost first, the stack top first, an unassigned local as null" $ do
      let at = stepAt "BINARY +" (explain "p.gld" adder "")
      (at >>= field "calls") `shouldBe` Just (JArray [JObject [("function", JString "add"), ("index", JInt 1), ("ip", JInt 2)], JObject [("function", JString "<main>"), ("index", JInt 0), ("ip", JInt 7)]])
      (at >>= field "stack") `shouldBe` Just (strings ["2", "40"])
      (at >>= field "locals") `shouldBe` Just (JArray [strings ["a", "40"], strings ["b", "2"], JArray [JString "total", JNull]])
      (at >>= field "line") `shouldBe` Just (JInt 2)
      (at >>= field "column") `shouldBe` Just (JInt 15)
    it "shows the globals the program has set, not the builtins" $ do
      let json = explain "p.gld" adder ""
      (stepAt "MAKE_CLOSURE 1" json >>= field "globals") `shouldBe` Just (JArray [])
      (stepAt "PUSH_NONE" json >>= field "globals") `shouldBe` Just (JArray [strings ["add", "<function add>"]])
    it "ends the trace with a runtime error" $ do
      let json = explain "p.gld" "print(1 / 0)\n" ""
      fmap (field "error") (reverse (steps json)) `shouldSatisfy` \case
        Just (JString message) : _ -> message == "p.gld:1:9: runtime error: division by zero"
        _ -> False
