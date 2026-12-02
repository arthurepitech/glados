module Glados.Lang.AgreementSpec (spec) where

import Glados.Bytecode.Compiler (compileProgram)
import Glados.Bytecode.Encoding (decode, encode, verify)
import Glados.Common.Output (collectOutput)
import Glados.Lang.Interpreter (Limits (..), interpret)
import Glados.Lang.Parser (parseProgram)
import Glados.Test.Generators (genRunnableProgram)
import Glados.Vm.Machine qualified as Vm
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec =
  describe "the compiler and the virtual machine" $ do
    it "print what the reference interpreter prints, and fail where it fails, on generated programs" $
      withMaxSuccess 500 $
        forAll genRunnableProgram $ \source ->
          counterexample source $ case parseProgram source of
            Left err -> counterexample (show err) False
            Right program -> case compileProgram "gen.gld" program of
              Left err -> counterexample (show err) False
              Right bytecode ->
                collectOutput (Vm.run bytecode "input\n") === collectOutput (interpret (Limits (Just 200000)) "gen.gld" program "input\n")
    it "run the bytecode read back from its file like the bytecode in memory" $
      withMaxSuccess 200 $
        forAll genRunnableProgram $ \source ->
          counterexample source $ case parseProgram source >>= compileProgram "gen.gld" of
            Left err -> counterexample (show err) False
            Right bytecode -> (decode (encode bytecode) >>= verify) === Right bytecode
