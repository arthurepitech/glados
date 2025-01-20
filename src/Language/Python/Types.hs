{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE StandaloneDeriving #-}

module Language.Python.Types
    ( PyValue(..)
    , PyExpr(..)
    , PyEnv
    , PyEval
    , mkPyFunction
    , toFloat
    ) where

import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad.Except
import GHC.Generics (Generic)
import Data.Binary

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
    | PyFString String [PyExpr]
    | PyPower PyExpr PyExpr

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
    show (PyFString _ exprs) = "f\"" ++ concatMap showFStringPart exprs ++ "\""
      where
        showFStringPart (PyLit (PyString s)) = s
        showFStringPart expr = "{" ++ show expr ++ "}"
    show (PyPower base pow) = show base ++ " ** " ++ show pow

-- Ajoutez cette instance
instance Eq PyExpr where
    PyLit v1 == PyLit v2 = v1 == v2
    PyVar s1 == PyVar s2 = s1 == s2
    PyAssign n1 e1 == PyAssign n2 e2 = n1 == n2 && e1 == e2
    PyBinOp op1 l1 r1 == PyBinOp op2 l2 r2 = op1 == op2 && l1 == l2 && r1 == r2
    PyUnaryOp op1 e1 == PyUnaryOp op2 e2 = op1 == op2 && e1 == e2
    PyFuncDef n1 p1 b1 == PyFuncDef n2 p2 b2 = n1 == n2 && p1 == p2 && b1 == b2
    PyFuncCall n1 a1 == PyFuncCall n2 a2 = n1 == n2 && a1 == a2
    PyReturn e1 == PyReturn e2 = e1 == e2
    PyFString s1 p1 == PyFString s2 p2 = s1 == s2 && p1 == p2
    PyPower b1 e1 == PyPower b2 e2 = b1 == b2 && e1 == e2
    _ == _ = False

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

-- Helper pour la conversion Int/Float
toFloat :: PyValue -> Double
toFloat (PyInt n) = fromIntegral n
toFloat (PyFloat f) = f
toFloat _ = error "Not a number"

-- Instance Eq améliorée pour gérer Int/Float comparisons
instance Eq PyValue where
    PyInt a == PyInt b = a == b
    PyFloat a == PyFloat b = a == b
    PyInt a == PyFloat b = fromIntegral a == b
    PyFloat a == PyInt b = a == fromIntegral b
    PyString a == PyString b = a == b
    PyBool a == PyBool b = a == b
    PyList a == PyList b = a == b
    PyNone == PyNone = True
    PyDict a == PyDict b = a == b
    PyReturnValue a == PyReturnValue b = a == b
    _ == _ = False

deriving instance Generic PyValue
instance Binary PyValue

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

-- Constructeur complet pour PyFunction
mkPyFunction :: [String] -> PyExpr -> PyEnv -> PyValue
mkPyFunction p b c = PyFunction 
    { params = p
    , body = b
    , closure = c
    }

deriving instance Generic PyExpr
instance Binary PyExpr
