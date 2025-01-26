-- | The command lines of @glados@ and @glados-vm@: the options, read by hand, and the only
-- code that reads files and writes to the terminal.
module Glados.Cli
  ( Options (..),
    Language (..),
    Mode (..),
    parseArguments,
    usage,
    gladosMain,
    vmMain,
    vmUsage,
  )
where

import Control.Exception (IOException, try)
import Data.ByteString qualified as B
import Glados.Bytecode.Compiler (compileProgram)
import Glados.Bytecode.Encoding (decode, encode, verify)
import Glados.Bytecode.Listing (listing)
import Glados.Common.Json (renderJson)
import Glados.Common.Output (Output (..), errorExit)
import Glados.Explain (explain)
import Glados.Lang.Describe (tokenText, treeText)
import Glados.Lang.Interpreter (interpret, unlimited)
import Glados.Lang.Lexer (tokenize)
import Glados.Lang.Parser (parseTokens)
import Glados.Lang.Position (LangError, renderLangError)
import Glados.Lisp.Run (runLisp)
import Glados.Vm.Machine qualified as Vm
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeExtension)
import System.IO (BufferMode (..), IOMode (..), TextEncoding, hFlush, hGetContents', hPutStr, hSetBuffering, hSetEncoding, mkTextEncoding, stderr, stdin, stdout, withFile)
import System.IO.Error (ioeGetErrorString)

data Language = Lisp | Glados
  deriving (Eq, Show)

data Mode
  = Run
  | Interpret
  | CompileTo !FilePath
  | ShowTokens
  | ShowTree
  | ShowBytecode
  | Explain
  | Help
  deriving (Eq, Show)

data Options = Options
  { optionLanguage :: !(Maybe Language),
    optionMode :: !Mode,
    optionFile :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

usage :: String
usage =
  unlines
    [ "Usage: glados [--lisp] [MODE] [FILE]",
      "",
      "Runs a program read from FILE, or from the standard input without one.",
      "",
      "  --lisp           part 1: the LISP, which behaves like Chez Scheme",
      "                   (also chosen by a FILE ending in .scm, .ss, .lisp or .lsp)",
      "",
      "Without --lisp, the GLaDOS language, compiled to bytecode and run by the virtual",
      "machine. Instead of running it:",
      "  -c, --compile OUT  write the bytecode to OUT, for glados-vm",
      "  --interpret        run it with the reference interpreter of the syntax tree",
      "  --tokens           print the tokens",
      "  --ast              print the syntax tree",
      "  --bytecode         print the bytecode",
      "  --explain          print all of the above and the steps of the machine, as JSON",
      "",
      "  -h, --help         print this help",
      "",
      "Errors are written on the error output, and the exit status is then 84."
    ]

-- | The options, or the reason they are wrong.
parseArguments :: [String] -> Either String Options
parseArguments = go (Options Nothing Run Nothing)
  where
    go options args = case args of
      [] -> finish options
      ("-h" : _) -> Right options {optionMode = Help}
      ("--help" : _) -> Right options {optionMode = Help}
      ("--lisp" : rest) -> go options {optionLanguage = Just Lisp} rest
      (flag : out : rest) | flag `elem` ["-c", "--compile"] -> mode (CompileTo out) options rest
      [flag] | flag `elem` ["-c", "--compile"] -> Left (flag <> " needs the name of the bytecode file to write")
      ("--interpret" : rest) -> mode Interpret options rest
      ("--tokens" : rest) -> mode ShowTokens options rest
      ("--ast" : rest) -> mode ShowTree options rest
      ("--bytecode" : rest) -> mode ShowBytecode options rest
      ("--explain" : rest) -> mode Explain options rest
      ("-" : rest) -> file "-" options rest
      (arg@('-' : _) : _) -> Left ("unknown option " <> arg)
      (path : rest) -> file path options rest
    mode m options rest
      | optionMode options /= Run = Left "choose one mode at most"
      | otherwise = go options {optionMode = m} rest
    file path options rest = case optionFile options of
      Just _ -> Left "give one file at most"
      Nothing -> go options {optionFile = Just path} rest
    finish options =
      let language = case (optionLanguage options, optionFile options) of
            (Just l, _) -> l
            (Nothing, Just path) | takeExtension path `elem` [".scm", ".ss", ".lisp", ".lsp"] -> Lisp
            _ -> Glados
       in if language == Lisp && optionMode options /= Run
            then Left "the modes other than running are for the GLaDOS language, not for --lisp"
            else Right options {optionLanguage = Just language}

-- | Writes a run's output as it comes; flushes the standard output before an error.
emit :: Output -> IO ExitCode
emit output = case output of
  Out text rest -> putStr text >> emit rest
  Err text rest -> hFlush stdout >> hPutStr stderr text >> emit rest
  Done code -> hFlush stdout >> pure code

setUpStreams :: IO ()
setUpStreams = do
  encoding <- textEncoding
  mapM_ (`hSetEncoding` encoding) [stdin, stdout, stderr]
  hSetBuffering stdout (BlockBuffering Nothing)

gladosMain :: IO ()
gladosMain = do
  setUpStreams
  args <- getArgs
  code <- case parseArguments args of
    Left problem -> emit (errorExit ("glados: " <> problem <> "\n\n" <> usage))
    Right options -> case optionMode options of
      Help -> putStr usage >> pure ExitSuccess
      _ ->
        readSource (optionFile options) >>= \case
          Left problem -> emit (errorExit problem)
          Right (name, text) -> perform options name text >>= emit
  exitWith code

-- | The program's text, and its name for error messages.
readSource :: Maybe FilePath -> IO (Either String (String, String))
readSource file = case file of
  Nothing -> Right . (,) "<stdin>" <$> getContents
  Just "-" -> Right . (,) "<stdin>" <$> getContents
  Just path -> do
    encoding <- textEncoding
    try (withFile path ReadMode (\h -> hSetEncoding h encoding >> hGetContents' h)) >>= \case
      Left err -> pure (Left ("glados: cannot read " <> path <> ": " <> ioeGetErrorString (err :: IOException)))
      Right text -> pure (Right (path, text))

-- | UTF-8 that keeps bytes which are not UTF-8 instead of failing on them: they come out as
-- they went in.
textEncoding :: IO TextEncoding
textEncoding = mkTextEncoding "UTF-8//ROUNDTRIP"

-- | The standard input left for the program: none when the program itself came from it.
programInput :: Options -> IO String
programInput options = case optionFile options of
  Just path | path /= "-" -> getContents
  _ -> pure ""

perform :: Options -> String -> String -> IO Output
perform options name text = case (optionLanguage options, optionMode options) of
  (Just Lisp, _) -> pure (runLisp text)
  (_, Run) -> withProgram $ \program -> withBytecode program $ \bytecode -> Vm.run bytecode <$> programInput options
  (_, Interpret) -> withProgram $ \program -> interpret unlimited name program <$> programInput options
  (_, CompileTo out) -> withProgram $ \program -> withBytecode program $ \bytecode ->
    try (B.writeFile out (encode bytecode)) >>= \case
      Left err -> pure (errorExit ("glados: cannot write " <> out <> ": " <> ioeGetErrorString (err :: IOException)))
      Right () -> pure (Done ExitSuccess)
  (_, ShowTokens) -> pure $ case tokenize text of
    Left err -> failed err
    Right tokens -> Out (unlines (map tokenText tokens)) (Done ExitSuccess)
  (_, ShowTree) -> withProgram (pure . (`Out` Done ExitSuccess) . treeText)
  (_, ShowBytecode) -> withProgram $ \program -> withBytecode program (pure . (`Out` Done ExitSuccess) . listing)
  (_, Explain) -> (\input -> Out (renderJson (explain name text input) <> "\n") (Done ExitSuccess)) <$> programInput options
  (_, Help) -> pure (Out usage (Done ExitSuccess))
  where
    failed :: LangError -> Output
    failed = errorExit . renderLangError name
    withProgram k = either (pure . failed) k (tokenize text >>= parseTokens)
    withBytecode program k = either (pure . failed) k (compileProgram name program)

vmUsage :: String
vmUsage =
  unlines
    [ "Usage: glados-vm FILE",
      "",
      "Runs the bytecode FILE that glados --compile wrote; the program reads the standard",
      "input. Errors are written on the error output, and the exit status is then 84."
    ]

vmMain :: IO ()
vmMain = do
  setUpStreams
  args <- getArgs
  code <- case args of
    [flag] | flag `elem` ["-h", "--help"] -> putStr vmUsage >> pure ExitSuccess
    [path] ->
      try (B.readFile path) >>= \case
        Left err -> emit (errorExit ("glados-vm: cannot read " <> path <> ": " <> ioeGetErrorString (err :: IOException)))
        Right bytes -> case decode bytes >>= verify of
          Left problem -> emit (errorExit ("glados-vm: " <> path <> ": " <> problem))
          Right program -> getContents >>= emit . Vm.run program
    _ -> emit (errorExit ("glados-vm: give one bytecode file\n\n" <> vmUsage))
  exitWith code
