module Types where

import Control.Monad.Except
import Control.Monad.Reader
import Data.IORef
import qualified Data.Map as Map

data SExpr
  = SInt Integer
  | SBool Bool
  | SString String
  | SSymbol String
  | SList [SExpr]
  deriving (Eq, Show)

data Expr
  = Number Integer
  | Boolean Bool
  | StringLiteral String
  | Symbol String
  | List [Expr]
  | Quote Expr
  | Define String Expr
  | Lambda [String] Expr
  | If Expr Expr Expr
  | Call Expr [Expr]
  | QuotedList [Expr]
  deriving (Eq, Show)

data Value
  = IntVal Integer
  | BoolVal Bool
  | StringVal String
  | SymbolVal String
  | ListVal [Value]
  | FuncVal [String] Expr Env
  | PrimFunc ([Value] -> Eval Value)
  | NullVal

type Env = IORef (Map.Map String Value)
type Eval a = ReaderT Env (ExceptT String IO) a

instance Show Value where
  show (IntVal n) = show n
  show (BoolVal b) = if b then "#t" else "#f"
  show (StringVal s) = show s
  show (SymbolVal s) = s
  show (ListVal vals) = "(" ++ unwords (map show vals) ++ ")"
  show (FuncVal _ _ _) = "<function>"
  show (PrimFunc _) = "<primitive>"
  show NullVal = "()"

instance Eq Value where
  IntVal x == IntVal y = x == y
  BoolVal x == BoolVal y = x == y
  StringVal x == StringVal y = x == y
  SymbolVal x == SymbolVal y = x == y
  ListVal x == ListVal y = x == y
  PrimFunc _ == PrimFunc _ = True
  FuncVal _ _ _ == FuncVal _ _ _ = True
  NullVal == NullVal = True
  _ == _ = False
