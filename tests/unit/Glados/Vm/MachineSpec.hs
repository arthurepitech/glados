module Glados.Vm.MachineSpec (spec) where

import Glados.Bytecode.Compiler (compileProgram)
import Glados.Bytecode.Listing (listing)
import Glados.Common.Output (collectOutput)
import Glados.Lang.Interpreter (interpret, unlimited)
import Glados.Lang.Parser (parseProgram)
import Glados.Lang.Position (renderLangError)
import Glados.Vm.Machine qualified as Vm
import System.Exit (ExitCode (..))
import Test.Hspec

-- | What the machine prints, after checking that the reference interpreter prints the same.
runBoth :: String -> String -> IO (String, String, ExitCode)
runBoth source input = case parseProgram source of
  Left err -> pure ("", renderLangError "t.gld" err <> "\n", ExitFailure 84)
  Right program -> do
    let reference = collectOutput (interpret unlimited "t.gld" program input)
        machine = either (\err -> ("", renderLangError "t.gld" err <> "\n", ExitFailure 84)) (\b -> collectOutput (Vm.run b input)) (compileProgram "t.gld" program)
    machine `shouldBe` reference
    pure machine

prints :: String -> String -> Expectation
prints source out = runBoth source "" >>= (`shouldBe` (out, "", ExitSuccess))

failsWith :: String -> String -> String -> Expectation
failsWith source out err = runBoth source "" >>= (`shouldBe` (out, "t.gld:" <> err <> "\n", ExitFailure 84))

lines' :: [String] -> String
lines' = unlines

spec :: Spec
spec = do
  describe "functions and scopes" $ do
    it "runs recursion, closures and lambdas" $
      lines'
        [ "def fact(n):",
          "    return 1 if n <= 1 else n * fact(n - 1)",
          "def adder(k):",
          "    return lambda x: x + k",
          "print(fact(20), adder(3)(4), (lambda: 'no args')())"
        ]
        `prints` "2432902008176640000 7 no args\n"
    it "makes a name assigned in a function local to all of it, as Python does"
      $ lines' ["x = 1", "def f():", "    print(x)", "    x = 2", "f()"]
        `failsWith` ""
      $ "3:11: runtime error: local variable 'x' referenced before assignment"
    it "lets a nested def call itself, and captures the variables around it when it runs" $
      lines'
        [ "def outer(n):",
          "    def count(k):",
          "        return 0 if k == 0 else 1 + count(k - 1)",
          "    def later():",
          "        return n",
          "    n = n + 1",
          "    return [count(n), later()]",
          "print(outer(3))"
        ]
        `prints` "[4, 3]\n"
    it "reports a captured variable that had no value yet"
      $ lines' ["def outer():", "    def f():", "        return g()", "    def g():", "        return 1", "    return f()", "print(outer())"]
        `failsWith` ""
      $ "3:16: runtime error: free variable 'g' referenced before assignment in enclosing scope"
    it "looks up globals when the code runs" $
      lines' ["def f():", "    return g()", "def g():", "    return 'late'", "print(f())"] `prints` "late\n"
    it "says how many arguments a function takes"
      $ lines' ["def f(a, b):", "    return a", "f(1)"] `failsWith` ""
      $ "3:2: runtime error: f() takes 2 arguments (1 given)"
    it "refuses to call what is not a function" $ "x = 1\nx(2)" `failsWith` "" $ "2:2: runtime error: int is not callable"
  describe "control flow" $ do
    it "loops with while, for, break and continue" $
      lines'
        [ "total = 0",
          "for c in 'abcde':",
          "    if c == 'b':",
          "        continue",
          "    if c == 'd':",
          "        break",
          "    total += 1",
          "i = 0",
          "while True:",
          "    i += 1",
          "    if i == 3:",
          "        break",
          "print(total, i)"
        ]
        `prints` "2 3\n"
    it "needs a bool for every condition" $ do
      "if 1:\n    pass" `failsWith` "" $ "1:1: runtime error: if needs a bool, not an int"
      "while []:\n    pass" `failsWith` "" $ "1:1: runtime error: while needs a bool, not a list"
      "x = True and 0" `failsWith` "" $ "1:10: runtime error: and needs a bool, not an int"
      "x = 1 if 'a' else 2" `failsWith` "" $ "1:7: runtime error: if needs a bool, not a str"
      "for x in 5:\n    pass" `failsWith` "" $ "1:1: runtime error: a for loop needs a list or a string, not an int"
    it "short-circuits and and or" $ "print(False and 1 / 0, True or 1 / 0)" `prints` "False True\n"
    it "reads the standard input with input()" $ do
      result <- runBoth "name = input('Who? ')\nprint('hi', name, int(input()) + 1)" "GLaDOS\n41\n"
      result `shouldBe` ("Who? hi GLaDOS 42\n", "", ExitSuccess)
  describe "the machine" $ do
    it "runs a million tail calls in constant space" $
      lines' ["def loop(n, acc):", "    if n == 0:", "        return acc", "    return loop(n - 1, acc + 1)", "print(loop(1000000, 0))"]
        `prints` "1000000\n"
    it "stops a recursion deeper than its limit"
      $ lines' ["def f(n):", "    return 1 + f(n + 1)", "f(0)"]
        `failsWith` ""
      $ "2:17: runtime error: maximum recursion depth exceeded (100000 calls)"
    it "points errors at the operator, the call or the bracket" $ do
      "x = [1, 2]\ny = x[7]" `failsWith` "" $ "2:6: runtime error: index 7 is out of range for a list of length 2"
      "print(1)\nprint(2 // 0)" `failsWith` "1\n" $ "2:9: runtime error: division by zero"
      "print(undefined_name)" `failsWith` "" $ "1:7: runtime error: name 'undefined_name' is not defined"
    it "keeps lists as values: an element assignment changes only the variable" $
      "a = [1, 2]\nb = a\nb[0] = 9\nprint(a, b)" `prints` "[1, 2] [9, 2]\n"
  describe "the compiler" $ do
    it "turns a returned call into a tail call" $
      fmap listing (parseProgram "def f(n):\n    return f(n)" >>= compileProgram "t.gld")
        `shouldSatisfy` either (const False) (elem "  2    TAIL_CALL 1" . lines)
    it "refuses return outside a function and break outside a loop" $ do
      "return 1" `failsWith` "" $ "1:1: error: return outside a function"
      "def f():\n    break" `failsWith` "" $ "2:5: error: break outside a loop"
