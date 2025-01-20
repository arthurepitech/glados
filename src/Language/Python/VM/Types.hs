{-# LANGUAGE DeriveGeneric #-}  -- Nécessaire pour la dérivation automatique des instances Binary

module Language.Python.VM.Types
    ( VMInstruction(..)
    , VMState(..)
    , Frame(..)
    , VMResult(..)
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
    | RETURN                -- Retour de fonction
    | JUMP Int              -- Saut inconditionnel
    | JUMP_IF_FALSE Int     -- Saut conditionnel
    | MAKE_LIST Int         -- Crée une liste avec n éléments
    | MAKE_FUNCTION         -- Crée une fonction (pas encore implémenté)
    | POP                   -- Dépile le sommet de la pile
    deriving (Show, Eq, Generic)

instance Binary VMInstruction

-- Frame d'exécution pour une meilleure isolation
data Frame = Frame 
    { frameLocals :: PyEnv         -- Variables locales de la frame
    , frameValues :: [PyValue]     -- Pile de valeurs de la frame
    , frameReturn :: Int           -- Adresse de retour (non utilisé ici)
    , frameParent :: Maybe Frame   -- Frame parente (pour la portée)
    } deriving (Show)

-- État de la machine virtuelle
data VMState = VMState 
    { globalEnv :: PyEnv          -- Environnement global
    , frames :: [Frame]           -- Pile des frames d'exécution
    , currentPC :: Int            -- Compteur ordinal (PC)
    , output :: [String]          -- Buffer de sortie accumulé
    } deriving (Show)

-- Type pour représenter le résultat d'une instruction
data VMResult 
    = Continue                    -- Continue l'exécution normalement
    | Return PyValue              -- Retourne une valeur
    | Jump Int                    -- Saut à une adresse
    | Print String                -- Affichage (démo)
    | Error String                -- Erreur
    deriving (Show)