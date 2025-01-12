{-# LANGUAGE FlexibleContexts #-}
module Language.C.Primitives
    ( initCPrimitives
    , primitives
    ) where

import Control.Monad.Reader
import Control.Monad.Except
import Data.IORef
import qualified Data.Map as Map
import Language.C.Types

-- Initialisation des primitives
initCPrimitives :: CEval ()
initCPrimitives = do
    env <- ask
    mapM_ (addPrimitive env) primitives
  where
    addPrimitive envRef (name, _) = do
        current <- liftIO $ readIORef envRef
        liftIO $ modifyIORef envRef $ \e ->
            e { functions = Map.insert name 
                (CFuncInfo 
                    { returnType = CIntType
                    , parameters = []
                    , body = ""
                    , closure = current
                    }) 
                (functions e) }

primitives :: [(String, [CValue] -> CEval CValue)]
primitives = [
    ("printf", printfImpl),
    ("scanf", scanfImpl),
    ("malloc", mallocImpl),
    ("free", freeImpl),
    ("strlen", strlenImpl),
    ("atoi", atoiImpl)
    ]

printfImpl :: [CValue] -> CEval CValue
printfImpl (CString fmt : args) = do
    liftIO $ putStr $ formatString fmt args
    return $ CInt 0
printfImpl _ = throwError $ CTypeError "printf: invalid arguments"

scanfImpl :: [CValue] -> CEval CValue
scanfImpl [CString fmt, _] = do
    input <- liftIO getLine
    case fmt of
        "%d" -> return $ CInt (read input)
        "%s" -> return $ CString input
        _ -> throwError $ CTypeError "scanf: unsupported format"
scanfImpl _ = throwError $ CTypeError "Invalid arguments to scanf"

mallocImpl :: [CValue] -> CEval CValue
mallocImpl [CInt size] = return $ CPointer size
mallocImpl _ = throwError $ CTypeError "malloc: invalid arguments"

freeImpl :: [CValue] -> CEval CValue
freeImpl [CPointer _] = return $ CInt 0
freeImpl _ = throwError $ CTypeError "free: invalid arguments"

strlenImpl :: [CValue] -> CEval CValue
strlenImpl [CString s] = return $ CInt $ fromIntegral $ length s
strlenImpl _ = throwError $ CTypeError "strlen: invalid arguments"

atoiImpl :: [CValue] -> CEval CValue
atoiImpl [CString s] = return $ CInt $ read s
atoiImpl _ = throwError $ CTypeError "atoi: invalid arguments"

formatString :: String -> [CValue] -> String
formatString fmt args = format fmt args
  where
    format [] _ = []
    format ('%':'d':rest) (CInt n:args') = show n ++ format rest args'
    format ('%':'s':rest) (CString s:args') = s ++ format rest args'
    format ('%':'c':rest) (CChar c:args') = c : format rest args'
    format (c:rest) args' = c : format rest args'
