module Language.Python.Types where

import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad.Except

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

type PyEnv = Map.Map String PyValue
type PyEval = ReaderT PyEnv (ExceptT String IO)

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
