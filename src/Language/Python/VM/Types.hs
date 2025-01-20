module Language.Python.VM.Types
    ( VMInstruction(..)
    , VMState(..)
    ) where

import qualified Data.Map as Map
import Language.Python.Types

data VMInstruction
    = LOAD_CONST PyValue    -- Charge une constante sur la pile
    | LOAD_VAR String       -- Charge une variable sur la pile
    | STORE_VAR String      -- Stocke une valeur dans une variable
    | BINARY_OP String      -- Opération binaire (+, -, *, /)
    | CALL String Int        -- Appel de fonction (nom, nombre d'arguments)
    | RETURN               -- Retourne de la fonction
    | JUMP Int             -- Saut inconditionnel
    | JUMP_IF_FALSE Int     -- Saut conditionnel
    deriving (Show, Eq)

data VMState = VMState
    { stack :: [PyValue]        -- Pile d'exécution
    , variables :: PyEnv        -- Variables locales
    , programCounter :: Int      -- Compteur ordinal
    } deriving (Show)