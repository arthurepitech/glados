module Language.Python.VM
    ( executeVM
    , deserialize
    , VMState(..)
    , VMInstruction(..)
    ) where

import Language.Python.VM.Types
import Language.Python.VM.Executor (executeVM)
import Language.Python.Compiler (deserialize)

-- Re-export des fonctions nécessaires
--
-- 'executeVM' exécute la liste d'instructions
-- 'deserialize' lit un .pyc compilé
-- 'VMState', 'VMInstruction' etc. pour manipuler la machine.