{-# LANGUAGE DeriveGeneric #-}

module Language.Python.VM.Types
    ( VMInstruction(..)
    , VMState(..)
    ) where

import qualified Data.Map as Map
import Language.Python.Types (PyValue, PyEnv)
import GHC.Generics (Generic)
import Data.Binary

-- Instructions de la machine virtuelle
data VMInstruction
    = LOAD_CONST PyValue    -- Charge une constante sur la pile
    | LOAD_VAR String       -- Charge une variable sur la pile
    | STORE_VAR String      -- Stocke une valeur dans une variable
    | BINARY_OP String      -- Opération binaire (+, -, *, /, **)
    | UNARY_OP String       -- Opération unaire (-)
    | CALL String Int       -- Appel de fonction (nom, nombre d'arguments)
    | RETURN               -- Retourne de la fonction
    | JUMP Int             -- Saut inconditionnel
    | JUMP_IF_FALSE Int    -- Saut conditionnel
    | MAKE_LIST Int        -- Crée une liste avec n éléments
    | MAKE_FUNCTION        -- Crée une fonction
    | POP                  -- Dépile le sommet de la pile
    deriving (Show, Eq, Generic)

instance Binary VMInstruction

-- État de la machine virtuelle
data VMState = VMState 
    { stack :: [PyValue]          -- Pile d'exécution
    , variables :: PyEnv          -- Variables locales
    , programCounter :: Int       -- Compteur ordinal
    , returnStack :: [[PyValue]]  -- Pile de retour pour les fonctions
    , frameStack :: [PyEnv]       -- Pile des environnements de fonction
    } deriving (Show)
