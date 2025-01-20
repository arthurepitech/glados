module Language.Python.Compiler
    ( compilePython
    , serialize
    , deserialize
    ) where

import Language.Python.Types
import Language.Python.VM.Types
import Language.Python.Parser (parsePython)
import Language.Python.Common (compile)
import qualified Data.ByteString.Lazy as BS
import Data.Binary (encode, decode)
import qualified Data.Map as Map

-- Fonction pour compiler une chaîne Python
compilePython :: String -> Either String [VMInstruction]
compilePython input = case parsePython input of
    Left err -> Left $ show err
    Right exprs -> Right $ concatMap compile exprs

-- Sérialisation des instructions VM
serialize :: [VMInstruction] -> BS.ByteString
serialize = encode

-- Désérialisation des instructions VM
deserialize :: BS.ByteString -> Either String [VMInstruction]
deserialize bs = Right $ decode bs