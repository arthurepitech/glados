module Types where

import Control.Monad.Except
import Control.Monad.Reader
import Data.IORef
import qualified Data.Map as Map

data SExpr
  = SInt Integer
  | SBool Bool
  | SSymbol String
  | SList [SExpr]
  deriving (Eq, Show)

data Expr
  = Number Integer
  | Boolean Bool
  | Symbol String
  | List [Expr]
  | Define String Expr
  | Lambda [String] Expr
  | If Expr Expr Expr
  | Call Expr [Expr]
  deriving (Eq, Show)

data Value
  = IntVal Integer
  | BoolVal Bool
  | FuncVal [String] Expr Env
  | PrimFunc ([Value] -> Eval Value)

type Env = IORef (Map.Map String Value)
type Eval a = ReaderT Env (ExceptT String IO) a

instance Show Value where
  show (IntVal n) = show n
  show (BoolVal b) = if b then "#t" else "#f"
  show (FuncVal _ _ _) = "<function>"
  show (PrimFunc _) = "<primitive>"