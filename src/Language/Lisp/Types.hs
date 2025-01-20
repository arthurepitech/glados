module Language.Lisp.Types where

import Data.IORef
import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad.Except

-- Types de base
data LispVal
    = LAtom String
    | LList [LispVal]
    | LNumber Integer
    | LString String
    | LBool Bool
    | LPrimFunc String
    | LFunc
        { params :: [String]
        , body :: LispVal
        , closure :: LispEnv
        }

type LispEnv = IORef (Map.Map String LispVal)
type PrimFunc = [LispVal] -> LispEval LispVal
type LispEval = ReaderT LispEnv (ExceptT LispError IO)

-- Types d'erreurs
data LispError
    = NumArgs Integer [LispVal]
    | TypeMismatch String LispVal
    | ParseError String
    | BadSpecialForm String LispVal
    | NotFunction String String
    | UnboundVar String
    | Default String

instance Show LispVal where
    show (LAtom name) = name
    show (LList contents) = "(" <> unwordsList contents <> ")"
    show (LNumber n) = show n
    show (LString s) = "\"" <> s <> "\""
    show (LBool True) = "#t"
    show (LBool False) = "#f"
    show (LPrimFunc name) = "<primitive " <> name <> ">"
    show (LFunc {params = args}) = "(lambda (" <> unwords args <> ") ...)"

instance Show LispError where
    show (UnboundVar message) = "Unbound variable: " <> message
    show (BadSpecialForm message form) = message <> ": " <> show form
    show (NotFunction message func) = message <> ": " <> show func
    show (NumArgs expected found) = "Expected " <> show expected 
                                   <> " args; found values " <> unwordsList found
    show (TypeMismatch expected found) = "Invalid type: expected " <> expected
                                        <> ", found " <> show found
    show (ParseError parseErr) = "Parse error at " <> parseErr
    show (Default message) = message

unwordsList :: [LispVal] -> String
unwordsList = unwords . fmap show
