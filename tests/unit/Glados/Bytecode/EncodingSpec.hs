module Glados.Bytecode.EncodingSpec (spec) where

import Data.ByteString qualified as B
import Glados.Bytecode.Compiler (compileProgram)
import Glados.Bytecode.Encoding
import Glados.Bytecode.Instruction
import Glados.Lang.Parser (parseProgram)
import Glados.Lang.Position (Pos (..))
import Test.Hspec
import Test.QuickCheck

compiled :: Program
compiled = either (error . show) id (parseProgram source >>= compileProgram "compiled.gld")
  where
    source =
      unlines
        [ "infixr 5 ++",
          "def (++)(a, b):",
          "    return a + b",
          "def make(k):",
          "    def inner(x):",
          "        return x * k + inner2(x)",
          "    def inner2(y):",
          "        return y",
          "    return inner",
          "s = 'héllo ✓ 𝄞'",
          "for c in s[1:]:",
          "    print(c, -2.5e300, 10 ** 30, -(10 ** 30), [1] ++ [2], make(2)(3) if True else None)"
        ]

spec :: Spec
spec = do
  describe "the bytecode file" $ do
    it "reads back exactly what it writes, strings in any script included" $
      (decode (encode compiled) >>= verify) `shouldBe` Right compiled
    it "starts with GLADOS and the format version" $
      B.take 7 (encode compiled) `shouldBe` B.pack [71, 76, 65, 68, 79, 83, formatVersion]
    it "refuses another file, an unknown version, a cut file and extra bytes" $ do
      decode (B.pack [1, 2, 3]) `shouldBe` Left "the file ends too early"
      decode (B.pack [80, 75, 3, 4, 20, 0, 0, 0]) `shouldBe` Left "not a GLaDOS bytecode file"
      decode (B.take 6 (encode compiled) <> B.pack [9]) `shouldBe` Left "bytecode format 9 is not supported (this machine reads format 1)"
      decode (B.take 40 (encode compiled)) `shouldSatisfy` either (const True) (const False)
      decode (encode compiled <> B.pack [0]) `shouldBe` Left "unexpected bytes after the program"
    it "never fails other than by refusing, whatever byte is damaged" $
      let bytes = encode compiled
       in forAll (choose (0, B.length bytes - 1)) $ \i -> forAll (choose (0, 255)) $ \b ->
            let damaged = B.take i bytes <> B.singleton b <> B.drop (i + 1) bytes
             in not (null (show (decode damaged >>= verify)))
  describe "verification" $ do
    it "accepts what the compiler writes" $ verify compiled `shouldBe` Right compiled
    it "refuses an index out of range, a missing return and a bad closure" $ do
      let top code = Program "x" [] [] [Function "<main>" 0 [] [] code (map (const (Pos 1 1)) code)]
      verify (top [PushConst 0, Return]) `shouldBe` Left "function 0 (<main>): no constant 0"
      verify (top [Jump 5, Return]) `shouldBe` Left "function 0 (<main>): no jump target 5"
      verify (top [PushNone]) `shouldBe` Left "function 0 (<main>): the code does not end with a return"
      verify (top [MakeClosure 0 [], Return]) `shouldBe` Left "function 0 (<main>): the top level cannot be a closure"
      verify (Program "x" [] [] []) `shouldBe` Left "the program has no top level"
