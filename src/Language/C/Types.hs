module Language.C.Types 
    ( CValue(..)
    , CExpr(..)
    , CLiteral(..)
    , COperator(..)
    , CEnv
    , CError(..)
    , PrimFunc
    , operatorToString
    ) where

import qualified Data.Map as Map

-- Type pour les fonctions primitives
type PrimFunc = [CValue] -> IO (Either String CValue)

-- Types de valeurs runtime
data CValue
    = CVInt Integer
    | CVChar Char
    | CVString String
    | CVVoid
    | CVFunction [(String, String)] CExpr CEnv
    | CVPrimitive PrimFunc

-- Instance Eq manuelle pour CValue
instance Eq CValue where
    (CVInt a) == (CVInt b) = a == b
    (CVChar a) == (CVChar b) = a == b
    (CVString a) == (CVString b) = a == b
    CVVoid == CVVoid = True
    (CVFunction ps1 _ _) == (CVFunction ps2 _ _) = ps1 == ps2
    (CVPrimitive _) == (CVPrimitive _) = True  -- Considère toutes les primitives égales
    _ == _ = False

-- Environnement
type CEnv = Map.Map String CValue

-- Littéraux
data CLiteral
    = CLInt Integer
    | CLChar Char
    | CLString String
    deriving (Show, Eq)

-- Opérateurs
data COperator
    = CAdd      -- +
    | CSub      -- -
    | CMul      -- *
    | CDiv      -- /
    | CMod      -- %
    | CEq       -- ==
    | CNeq      -- !=
    | CLt       -- <
    | CGt       -- >
    | CLte      -- <=
    | CGte      -- >=
    | CAnd      -- &&
    | COr       -- ||
    | CNot      -- !
    deriving (Show, Eq)

-- AST pour le langage C
data CExpr
    -- Expressions de base
    = CLit CLiteral                    -- Littéraux (int, char, string)
    | CVar String                      -- Variables
    | CAssign String CExpr            -- Assignation
    
    -- Opérations
    | CBinary COperator CExpr CExpr   -- Opérations binaires
    | CUnary COperator CExpr          -- Opérations unaires
    
    -- Contrôle de flux
    | CBlock [CExpr]                  -- Bloc de code
    | CIf CExpr CExpr CExpr          -- if-then-else
    | CWhile CExpr CExpr             -- while
    | CFor CExpr CExpr CExpr CExpr   -- for
    
    -- Fonctions et includes
    | CFuncCall String [CExpr]        -- Appel de fonction
    | CInclude String                 -- Directive include
    | CFuncDef String String [(String, String)] CExpr  -- type nom [(type_param, nom_param)] corps
    | CReturn CExpr                                    -- return expr
    deriving (Show, Eq)

-- Erreurs
data CError
    = CParseError String              -- Erreur de parsing
    | CRuntimeError String            -- Erreur d'exécution
    | CTypeError String               -- Erreur de type
    deriving (Show, Eq)

-- Fonctions utilitaires pour convertir les opérateurs en string
operatorToString :: COperator -> String
operatorToString op = case op of
    CAdd -> "+"
    CSub -> "-"
    CMul -> "*"
    CDiv -> "/"
    CMod -> "%"
    CEq  -> "=="
    CNeq -> "!="
    CLt  -> "<"
    CGt  -> ">"
    CLte -> "<="
    CGte -> ">="
    CAnd -> "&&"
    COr  -> "||"
    CNot -> "!"

-- Instance Show personnalisée pour CValue
instance Show CValue where
    show (CVInt n) = show n
    show (CVChar c) = show c
    show (CVString s) = show s
    show CVVoid = "void"
    show (CVFunction params _ _) = "<function:" ++ show (map snd params) ++ ">"
    show (CVPrimitive _) = "<primitive>"
