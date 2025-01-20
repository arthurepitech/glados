module Language.Python.VM
    ( executeVM
    , deserialize
    , VMState(..)
    , VMInstruction(..)
    ) where

import Language.Python.VM.Types
import Language.Python.VM.Executor (executeVM)
import Language.Python.Compiler (deserialize)

-- | Module principal de la machine virtuelle Python
-- | Expose les fonctionnalités essentielles pour exécuter du bytecode Python:
-- | - executeVM: Exécute une séquence d'instructions bytecode
-- | - deserialize: Charge et décode un fichier .pyc compilé
-- | - VMState: État complet de la machine virtuelle
-- | - VMInstruction: Instructions supportées par la VM