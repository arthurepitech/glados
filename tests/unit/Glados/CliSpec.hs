module Glados.CliSpec (spec) where

import Glados.Cli
import Test.Hspec

spec :: Spec
spec = describe "the options" $ do
  it "runs the GLaDOS language from the standard input by default" $
    parseArguments [] `shouldBe` Right (Options (Just Glados) Run Nothing)
  it "chooses the LISP with --lisp or by the extension of the file" $ do
    parseArguments ["--lisp"] `shouldBe` Right (Options (Just Lisp) Run Nothing)
    parseArguments ["foo.scm"] `shouldBe` Right (Options (Just Lisp) Run (Just "foo.scm"))
    parseArguments ["prog.gld"] `shouldBe` Right (Options (Just Glados) Run (Just "prog.gld"))
  it "reads each mode" $ do
    parseArguments ["-c", "out.gbc", "p.gld"] `shouldBe` Right (Options (Just Glados) (CompileTo "out.gbc") (Just "p.gld"))
    parseArguments ["--bytecode", "-"] `shouldBe` Right (Options (Just Glados) ShowBytecode (Just "-"))
    mapM_ (\(flag, mode) -> parseArguments [flag] `shouldBe` Right (Options (Just Glados) mode Nothing)) [("--tokens", ShowTokens), ("--ast", ShowTree), ("--interpret", Interpret), ("--explain", Explain)]
    parseArguments ["--help", "--bogus"] `shouldBe` Right (Options Nothing Help Nothing)
  it "refuses what makes no sense" $ do
    parseArguments ["--bogus"] `shouldBe` Left "unknown option --bogus"
    parseArguments ["a", "b"] `shouldBe` Left "give one file at most"
    parseArguments ["--tokens", "--ast"] `shouldBe` Left "choose one mode at most"
    parseArguments ["-c"] `shouldBe` Left "-c needs the name of the bytecode file to write"
    parseArguments ["--lisp", "--tokens"] `shouldBe` Left "the modes other than running are for the GLaDOS language, not for --lisp"
  it "has a usage that lists every option" $
    mapM_ (\flag -> usage `shouldContain` flag) ["--lisp", "--compile", "--interpret", "--tokens", "--ast", "--bytecode", "--explain", "--help", "84"]
