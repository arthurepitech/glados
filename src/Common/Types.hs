module Common.Types where

import           Control.Monad.Except
import           Control.Monad.Reader
import           Data.IORef
import qualified Data.Map             as Map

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

data TypeError
  = TypeMismatch String String
  | UnboundVariable String
  | DivisionByZero
  | EmptyList
  | NotAFunction String
  | InvalidArguments String
  | InvalidExpression String
  | Default String
  deriving (Eq)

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

data EvalContext = EvalContext {
    envRef         :: Env,
    recursionDepth :: Int
}

type Eval a = ReaderT EvalContext (ExceptT TypeError IO) a

maxRecursionDepth :: Int
maxRecursionDepth = 1000

instance Show Value where
  show (IntVal n)      = show n
  show (BoolVal True)  = "#t"
  show (BoolVal False) = "#f"
  show (StringVal s)   = show s
  show (SymbolVal s)   = s
  show (ListVal vs)    = "(" ++ unwords (map show vs) ++ ")"
  show FuncVal{}       = "<function>"
  show (PrimFunc _)    = "<primitive>"
  show NullVal         = "()"

instance Eq Value where
  IntVal x == IntVal y       = x == y
  BoolVal x == BoolVal y     = x == y
  StringVal x == StringVal y = x == y
  SymbolVal x == SymbolVal y = x == y
  ListVal x == ListVal y     = x == y
  NullVal == NullVal         = True
  _ == _                     = False

getType :: Value -> String
getType (IntVal _)    = "Integer"
getType (BoolVal _)   = "Boolean"
getType (StringVal _) = "String"
getType (SymbolVal _) = "Symbol"
getType (ListVal _)   = "List"
getType FuncVal{}     = "Function"
getType (PrimFunc _)  = "Primitive Function"
getType NullVal       = "Null"

instance Show TypeError where
  show (TypeMismatch expected got) =
    "Type error: expected " ++ expected ++ " but got " ++ got
  show (UnboundVariable var) =
    "Unbound variable: " ++ var
  show DivisionByZero =
    "Error: division by zero"
  show EmptyList =
    "Error: empty list"
  show (NotAFunction t) =
    "Error: expected function but got " ++ t
  show (InvalidArguments msg) =
    "Error: " ++ msg
  show (InvalidExpression msg) =
    "Error: " ++ msg
  show (Default msg) =
    "Error: " ++ msg

-- | Helper pour les opérations sur les chaînes
isString :: Value -> Bool
isString (StringVal _) = True
isString _            = False

-- | Helper pour extraire une chaîne
extractString :: Value -> Either TypeError String
extractString (StringVal s) = Right s
extractString x = Left $ TypeMismatch "String" (getType x)
