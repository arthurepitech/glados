module Language.C.Types where

import qualified Data.Map as Map

-- Types de base
data CValue
    = CInt Integer
    | CVoid
    deriving (Show, Eq)

type CEnv = Map.Map String CValue

-- AST pour le langage C
data CExpr
    = CInt Integer
    | CVar String
    | CAssign String CExpr
    | CBinOp String CExpr CExpr
    | CUnaryOp String CExpr
    | CBlock [CExpr]
    | CIf CExpr CExpr CExpr
    | CWhile CExpr CExpr
    | CFor CExpr CExpr CExpr CExpr
    | CInclude String
    deriving (Show)

-- Erreurs
data CError
    = CParseError String
    | CRuntimeError String
    deriving (Show)
