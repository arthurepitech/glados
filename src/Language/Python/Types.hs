module Language.Python.Types
    ( PyValue(..)
    , PyExpr(..)
    , PyEnv
    , PyEval
    , mkPyFunction
    ) where

import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad.Except

data PyExpr 
    = PyLit PyValue
    | PyVar String
    | PyAssign String PyExpr
    | PyBinOp String PyExpr PyExpr
    | PyUnaryOp String PyExpr
    | PyIf PyExpr PyExpr PyExpr
    | PyWhile PyExpr PyExpr
    | PyFor String PyExpr PyExpr
    | PyBlock [PyExpr]
    | PyFuncDef String [String] PyExpr
    | PyFuncCall String [PyExpr]
    | PyReturn PyExpr

-- Instance Show pour PyExpr
instance Show PyExpr where
    show (PyLit val) = show val
    show (PyVar name) = name
    show (PyAssign name expr) = name ++ " = " ++ show expr
    show (PyBinOp op left right) = "(" ++ show left ++ " " ++ op ++ " " ++ show right ++ ")"
    show (PyUnaryOp op expr) = op ++ show expr
    show (PyIf cond then' else') = "if " ++ show cond ++ ": " ++ show then' ++ " else: " ++ show else'
    show (PyWhile cond bodyExpr) = "while " ++ show cond ++ ": " ++ show bodyExpr
    show (PyFor var iter bodyExpr) = "for " ++ var ++ " in " ++ show iter ++ ": " ++ show bodyExpr
    show (PyBlock exprs) = "{\n" ++ unlines (map show exprs) ++ "}"
    show (PyFuncDef name paramList bodyExpr) = "def " ++ name ++ "(" ++ unwords paramList ++ "): " ++ show bodyExpr
    show (PyFuncCall name args) = name ++ "(" ++ unwords (map show args) ++ ")"
    show (PyReturn expr) = "return " ++ show expr

data PyValue
    = PyInt Integer
    | PyFloat Double 
    | PyString String
    | PyBool Bool
    | PyList [PyValue]
    | PyDict (Map.Map String PyValue)
    | PyNone
    | PyFunction 
        { params :: [String]
        , body :: PyExpr
        , closure :: PyEnv
        }
    | PyPrimFunc String
    | PyReturnValue PyValue

-- Constructeur complet pour PyFunction
mkPyFunction :: [String] -> PyExpr -> PyEnv -> PyValue
mkPyFunction p b c = PyFunction 
    { params = p
    , body = b
    , closure = c
    }

-- Instance Eq pour PyValue
instance Eq PyValue where
    PyInt a == PyInt b = a == b
    PyFloat a == PyFloat b = a == b
    PyString a == PyString b = a == b
    PyBool a == PyBool b = a == b
    PyList a == PyList b = a == b
    PyNone == PyNone = True
    PyDict a == PyDict b = a == b
    PyReturnValue a == PyReturnValue b = a == b
    _ == _ = False

type PyEnv = Map.Map String PyValue
type PyEval = ReaderT PyEnv (ExceptT String IO)

-- Instance Show pour PyValue
instance Show PyValue where
    show (PyInt n) = show n
    show (PyFloat f) = show f
    show (PyString s) = show s
    show (PyBool True) = "True"
    show (PyBool False) = "False"
    show (PyList items) = "[" ++ unwords (map show items) ++ "]"
    show (PyDict items) = "{" ++ unwords (map showKV (Map.toList items)) ++ "}"
        where showKV (k,v) = show k ++ ": " ++ show v
    show PyNone = "None"
    show (PyFunction {params = args}) = "<function(" ++ unwords args ++ ")>"
    show (PyPrimFunc name) = "<primitive " ++ name ++ ">"
    show (PyReturnValue val) = show val
