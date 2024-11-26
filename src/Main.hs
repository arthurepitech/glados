module Main where

import Parser (parseProgram, sexprToExpr)
import Evaluator
import Builtins (primitives)
import System.Environment (getArgs)
import System.IO
import Control.Monad.Except
import System.Exit (exitWith, ExitCode(..))

main :: IO ()
main = do
  args <- getArgs
  input <- getContents
  case parseProgram input of
    Left err -> do
      hPutStrLn stderr ("Error: " ++ show err)
      exitWith (ExitFailure 84)
    Right sexprs -> do
      let exprs = mapM sexprToExpr sexprs
      case exprs of
        Left err -> do
          hPutStrLn stderr ("Error: " ++ err)
          exitWith (ExitFailure 84)
        Right exprList -> runProgram exprList
