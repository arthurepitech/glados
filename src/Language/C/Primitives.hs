{-# LANGUAGE FlexibleContexts #-}
module Language.C.Primitives
    ( primitives
    , initPrimitives
    ) where

import qualified Data.Map as Map
import System.IO
import Language.C.Types (CValue(..), CEnv, PrimFunc)

primitives :: [(String, PrimFunc)]
primitives = 
    [ ("printf", printfImpl)
    , ("scanf", scanfImpl)
    , ("strlen", strlenImpl)
    , ("atoi", atoiImpl)
    ]

initPrimitives :: CEnv
initPrimitives = Map.fromList $ map (\(name, f) -> (name, CVPrimitive f)) primitives

-- Implémentations des primitives
printfImpl :: PrimFunc
printfImpl (CVString fmt : args) = do
    let formatted = formatString fmt args
    putStr formatted
    hFlush stdout
    return $ Right CVVoid
printfImpl args = do
    mapM_ (\arg -> do
        putStr (show arg)
        hFlush stdout) args
    return $ Right CVVoid

scanfImpl :: PrimFunc
scanfImpl [CVString _] = do
    input <- getLine
    return $ Right $ CVString input
scanfImpl _ = return $ Left "scanf: format string attendu"

strlenImpl :: PrimFunc
strlenImpl [CVString s] = return $ Right $ CVInt $ toInteger $ length s
strlenImpl _ = return $ Left "strlen: string attendu"

atoiImpl :: PrimFunc
atoiImpl [CVString s] = case reads s of
    [(n, "")] -> return $ Right $ CVInt n
    _ -> return $ Left "atoi: format de nombre invalide"
atoiImpl _ = return $ Left "atoi: string attendu"

-- Fonction helper pour formatter les chaînes
formatString :: String -> [CValue] -> String
formatString [] _ = []
formatString ('%':c:rest) (arg:args) = case c of
    'd' -> case arg of
        CVInt n -> show n ++ formatString rest args
        _ -> "<?>" ++ formatString rest args
    's' -> case arg of
        CVString s -> s ++ formatString rest args
        _ -> "<?>" ++ formatString rest args
    'c' -> case arg of
        CVChar c' -> c' : formatString rest args
        _ -> '?' : formatString rest args
    'n' -> '\n' : formatString rest (arg:args)
    _ -> c : formatString rest (arg:args)
formatString (c:rest) args = c : formatString rest args
