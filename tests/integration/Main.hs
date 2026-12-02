-- | The binaries as a user runs them: every example program in every way it can be run, the
-- golden programs of part 1 against what Chez Scheme printed, and the command lines.
--
-- GLADOS and GLADOS_VM name the binaries to test (the Makefile gives those it built);
-- otherwise they are looked up on the PATH.
module Main (main) where

import Control.Monad (forM_, unless)
import Data.Char (digitToInt, isDigit)
import Data.List (isInfixOf, isSuffixOf, sort)
import Data.Maybe (fromMaybe)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Directory (doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, takeBaseName, (<.>), (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode)
import Test.Hspec

data Binaries = Binaries {glados :: FilePath, gladosVm :: FilePath}

-- | Standard output, error output and exit status.
type Result = (String, String, ExitCode)

run :: FilePath -> [String] -> String -> IO Result
run binary args input = do
  (code, out, err) <- readCreateProcessWithExitCode (proc binary args) input
  pure (out, err, code)

-- | The expected result of a program, from NAME.out, NAME.err and NAME.code.
expected :: FilePath -> IO Result
expected base = do
  out <- readIfThere (base <.> "out")
  err <- readIfThere (base <.> "err")
  code <- readFile (base <.> "code")
  pure (out, err, status code)
  where
    readIfThere path = doesFileExist path >>= \exists -> if exists then readFile path else pure ""

-- | The exit status written in a .code file.
status :: String -> ExitCode
status text = case foldl (\acc c -> acc * 10 + digitToInt c) 0 (filter isDigit text) of
  0 -> ExitSuccess
  n -> ExitFailure n

programs :: FilePath -> String -> IO [FilePath]
programs directory extension = sort . map (directory </>) . filter (extension `isSuffixOf`) <$> listDirectory directory

main :: IO ()
main = do
  setLocaleEncoding utf8
  gladosPath <- fromMaybe "glados" <$> lookupEnv "GLADOS"
  vmPath <- fromMaybe "glados-vm" <$> lookupEnv "GLADOS_VM"
  let binaries = Binaries gladosPath vmPath
  gladosPrograms <- programs "examples/glados" ".gld"
  lispPrograms <- programs "examples/lisp" ".scm"
  goldenPrograms <- programs "tests/golden/lisp" ".scm"
  differences <- map (fmap (drop 1) . break (== '\t')) . filter (\l -> not (null l) && take 1 l /= "#") . lines <$> readFile "tests/golden/differences.txt"
  hspec $ do
    describe "the examples of the GLaDOS language" $ forM_ gladosPrograms $ \path -> do
      let name = takeBaseName path
          base = "tests/integration/expected/glados" </> name
      describe name $ do
        it "runs from a file" $ do
          input <- inputOf path
          result <- run (glados binaries) [path] input
          expected base >>= (result `shouldBe`)
        readsInput <- runIO (not . null <$> inputOf path)
        unless readsInput $ it "runs from the standard input" $ do
          source <- readFile path
          result <- run (glados binaries) [] source
          (out, err, code) <- expected base
          result `shouldBe` (out, replace path "<stdin>" err, code)
        it "runs the same with the reference interpreter" $ do
          input <- inputOf path
          result <- run (glados binaries) ["--interpret", path] input
          expected base >>= (result `shouldBe`)
        it "runs the same compiled to a file, then by glados-vm" $ withSystemTempDirectory "glados" $ \directory -> do
          let bytecode = directory </> name <.> "gbc"
          compiled <- run (glados binaries) ["--compile", bytecode, path] ""
          (out, err, code) <- expected base
          if code == ExitSuccess || "runtime error" `isInfixOf` err
            then do
              compiled `shouldBe` ("", "", ExitSuccess)
              input <- inputOf path
              result <- run (gladosVm binaries) [bytecode] input
              result `shouldBe` (out, err, code)
            else compiled `shouldBe` ("", err, code)
    describe "the examples of part 1" $ forM_ lispPrograms $ \path -> do
      let name = takeBaseName path
          base = "tests/integration/expected/lisp" </> name
      it (name <> " from a file and from the standard input") $ do
        want <- expected base
        run (glados binaries) [path] "" >>= (`shouldBe` want)
        readFile path >>= run (glados binaries) ["--lisp"] >>= (`shouldBe` want)
    describe "part 1 against Chez Scheme" $ forM_ goldenPrograms $ \path -> do
      let name = takeBaseName path
      case lookup name differences of
        Nothing -> it (name <> " prints what Chez prints") $ do
          chez <- expected ("tests/golden/chez" </> name)
          readFile path >>= run (glados binaries) ["--lisp"] >>= (`shouldBe` chez)
        Just reason -> it (name <> " differs on purpose: " <> reason) $ do
          chez <- expected ("tests/golden/chez" </> name)
          own <- expected ("tests/golden/glados" </> name)
          own `shouldNotBe` chez
          readFile path >>= run (glados binaries) ["--lisp"] >>= (`shouldBe` own)
    describe "the command line" $ do
      it "prints its usage with --help, with status 0" $ do
        (out, err, code) <- run (glados binaries) ["--help"] ""
        (take 13 out, err, code) `shouldBe` ("Usage: glados", "", ExitSuccess)
      it "refuses an unknown option with status 84" $ do
        (out, err, code) <- run (glados binaries) ["--bogus"] ""
        (out, take 30 err, code) `shouldBe` ("", "glados: unknown option --bogus", ExitFailure 84)
      it "refuses a file it cannot read with status 84" $ do
        (out, err, code) <- run (glados binaries) ["no/such/file.gld"] ""
        (out, take 37 err, code) `shouldBe` ("", "glados: cannot read no/such/file.gld:", ExitFailure 84)
      it "reports a syntax error with its place and status 84" $
        run (glados binaries) [] "x = (1 +\n" >>= (`shouldBe` ("", "<stdin>:1:5: syntax error: this ( is never closed\n", ExitFailure 84))
      it "prints the tokens, the tree and the bytecode" $ do
        (tokens, _, _) <- run (glados binaries) ["--tokens"] "x = 1\n"
        lines tokens `shouldBe` ["1:1     name      x", "1:3     assign    =", "1:5     int       1", "1:5     newline   NEWLINE", "1:5     end       END"]
        (tree, _, _) <- run (glados binaries) ["--ast"] "x = 1\n"
        lines tree `shouldBe` ["assign x  @1:1", "  int 1  @1:5"]
        (bytecode, _, code) <- run (glados binaries) ["--bytecode"] "x = 1\n"
        (take 2 (lines bytecode), code) `shouldBe` (["function 0 <main> (0 parameters)", "  locals: none"], ExitSuccess)
      it "explains a program as JSON" $ do
        (out, _, code) <- run (glados binaries) ["--explain"] "print(1)\n"
        (take 11 out, code) `shouldBe` ("{\"tokens\":[", ExitSuccess)
      it "has glados-vm refuse what is not bytecode, with status 84" $ withSystemTempDirectory "glados" $ \directory -> do
        let path = directory </> "not.gbc"
        writeFile path "print(1)\n"
        run (gladosVm binaries) [path] "" >>= (`shouldBe` ("", "glados-vm: " <> path <> ": not a GLaDOS bytecode file\n", ExitFailure 84))
      it "has glados-vm need exactly one file" $ do
        (_, err, code) <- run (gladosVm binaries) [] ""
        (take 30 err, code) `shouldBe` ("glados-vm: give one bytecode f", ExitFailure 84)
  where
    inputOf path = do
      let input = dropExtension path <.> "in"
      exists <- doesFileExist input
      if exists then readFile input else pure ""
    replace old new text = case text of
      [] -> []
      _ | take (length old) text == old -> new <> replace old new (drop (length old) text)
      c : rest -> c : replace old new rest
