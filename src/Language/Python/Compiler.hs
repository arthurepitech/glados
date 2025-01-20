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

-- | Prend du code source Python en entrée et le compile en instructions pour la machine virtuelle.
-- | En cas d'erreur de parsing, retourne l'erreur sous forme de chaîne.
-- | En cas de succès, retourne la liste des instructions compilées.
compilePython :: String -> Either String [VMInstruction]
compilePython input = case parsePython input of
    Left err -> Left $ show err
    Right exprs -> Right $ concatMap compile exprs

-- | Convertit une liste d'instructions de la machine virtuelle en ByteString
-- | pour pouvoir les sauvegarder dans un fichier ou les transmettre sur le réseau
serialize :: [VMInstruction] -> BS.ByteString
serialize = encode

-- | Convertit un ByteString en liste d'instructions de la machine virtuelle
-- | Utilisé pour charger des instructions précédemment sérialisées
deserialize :: BS.ByteString -> Either String [VMInstruction]
deserialize bs = Right $ decode bs
