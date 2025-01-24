{-# LANGUAGE FlexibleContexts #-}  -- Nécessaire pour ReaderT/ExceptT stack
module Language.Lisp.Primitives
    ( primitives
    , primitiveFunctions
    ) where

import Control.Monad.Except
import Language.Lisp.Types

primitives :: [(String, PrimFunc)]
primitives = [ 
    -- Arithmétique
    ("+", numericBinop (+)),
    ("-", numericBinop (-)),
    ("*", numericBinop (*)),
    ("div", divOp),
    ("mod", numericBinop mod),
    -- Comparaisons
    ("=", numBoolBinop (==)),
    ("<", numBoolBinop (<)),
    (">", numBoolBinop (>)),
    (">=", numBoolBinop (>=)),
    ("<=", numBoolBinop (<=)),
    ("!=", numBoolBinop (/=)),
    -- Booléens
    ("and", boolBoolBinop (&&)),
    ("or", boolBoolBinop (||)),
    ("not", unaryOp notOp),
    -- Listes
    ("car", car),
    ("cdr", cdr), 
    ("cons", cons),
    ("list", list),
    ("length", listLength),
    ("null?", isNull),
    ("list?", isList),
    ("make-list", makeList),
    -- Prédicats
    ("symbol?", isSymbol),
    ("number?", isNumber),
    ("string?", isString),
    ("boolean?", isBoolean),
    -- Chaînes
    ("string-append", stringAppend),
    ("string-length", stringLength),
    ("string=?", stringEq),
    -- Math
    ("abs", numericUnaryOp abs),
    ("max", numericFoldOp max),
    ("min", numericFoldOp min),
    ("fact", factorial)
    ]

primitiveFunctions :: [(String, LispVal)]
primitiveFunctions = fmap (\(name, _) -> (name, LPrimFunc name)) primitives

-- Opérations numériques
numericBinop :: (Integer -> Integer -> Integer) -> [LispVal] -> LispEval LispVal
numericBinop _ [] = throwError $ NumArgs 2 []
numericBinop _ singleVal@[_] = throwError $ NumArgs 2 singleVal
numericBinop op params = LNumber . foldl1 op <$> mapM unpackNum params

numericUnaryOp :: (Integer -> Integer) -> [LispVal] -> LispEval LispVal
numericUnaryOp op [x] = LNumber . op <$> unpackNum x
numericUnaryOp _ args = throwError $ NumArgs 1 args

numericFoldOp :: (Integer -> Integer -> Integer) -> [LispVal] -> LispEval LispVal
numericFoldOp _ [] = throwError $ NumArgs 1 []
numericFoldOp op params = LNumber . foldl1 op <$> mapM unpackNum params

-- Division sécurisée
divOp :: [LispVal] -> LispEval LispVal
divOp [_, LNumber 0] = throwError $ Default "Error: division by zero"
divOp [x, y] = do
    n1 <- unpackNum x
    n2 <- unpackNum y
    return . LNumber $ div n1 n2
divOp badArgList = throwError $ NumArgs 2 badArgList

-- Factorielle
factorial :: [LispVal] -> LispEval LispVal
factorial [LNumber n]
    | n < 0 = throwError $ Default "factorial: negative number"
    | otherwise = return . LNumber $ product [1..n]
factorial [notNum] = throwError $ TypeMismatch "number" notNum
factorial badArgList = throwError $ NumArgs 1 badArgList

-- Make-list
makeList :: [LispVal] -> LispEval LispVal
makeList [LNumber n, val]
    | n < 0 = throwError $ Default "make-list: negative length"
    | otherwise = return . LList $ replicate (fromInteger n) val
makeList [notNum, _] = throwError $ TypeMismatch "number" notNum
makeList badArgList = throwError $ NumArgs 2 badArgList

-- Opérations booléennes
numBoolBinop :: (Integer -> Integer -> Bool) -> [LispVal] -> LispEval LispVal
numBoolBinop op [x, y] = do
    left <- unpackNum x
    right <- unpackNum y
    return . LBool $ op left right
numBoolBinop op params = throwError $ NumArgs 2 params

boolBoolBinop :: (Bool -> Bool -> Bool) -> [LispVal] -> LispEval LispVal
boolBoolBinop op params = do
    bools <- mapM unpackBool params
    return . LBool $ foldl1 op bools

unaryOp :: (LispVal -> LispEval LispVal) -> [LispVal] -> LispEval LispVal
unaryOp f [v] = f v
unaryOp _ args = throwError $ NumArgs 1 args

notOp :: LispVal -> LispEval LispVal
notOp (LBool b) = return . LBool $ not b
notOp notBool = throwError $ TypeMismatch "boolean" notBool

-- Opérations sur les listes
car :: [LispVal] -> LispEval LispVal
car [LList (x:_)] = return x
car [badArg] = throwError $ TypeMismatch "list" badArg
car badArgList = throwError $ NumArgs 1 badArgList

cdr :: [LispVal] -> LispEval LispVal
cdr [LList (_:xs)] = return $ LList xs
cdr [badArg] = throwError $ TypeMismatch "list" badArg
cdr badArgList = throwError $ NumArgs 1 badArgList

cons :: [LispVal] -> LispEval LispVal
cons [x, LList xs] = return $ LList (x:xs)
cons [x, y] = return $ LList [x, y]
cons badArgList = throwError $ NumArgs 2 badArgList

list :: [LispVal] -> LispEval LispVal
list = return . LList

listLength :: [LispVal] -> LispEval LispVal
listLength [LList xs] = return . LNumber . toInteger $ length xs
listLength [badArg] = throwError $ TypeMismatch "list" badArg
listLength badArgList = throwError $ NumArgs 1 badArgList

-- Prédicats
isNull :: [LispVal] -> LispEval LispVal
isNull [LList []] = return $ LBool True
isNull [_] = return $ LBool False
isNull badArgs = throwError $ NumArgs 1 badArgs

isList :: [LispVal] -> LispEval LispVal
isList [LList _] = return $ LBool True
isList [_] = return $ LBool False
isList badArgs = throwError $ NumArgs 1 badArgs

isSymbol :: [LispVal] -> LispEval LispVal
isSymbol [LAtom _] = return $ LBool True
isSymbol [_] = return $ LBool False
isSymbol badArgs = throwError $ NumArgs 1 badArgs

isNumber :: [LispVal] -> LispEval LispVal
isNumber [LNumber _] = return $ LBool True
isNumber [_] = return $ LBool False
isNumber badArgs = throwError $ NumArgs 1 badArgs

isString :: [LispVal] -> LispEval LispVal
isString [LString _] = return $ LBool True
isString [_] = return $ LBool False
isString badArgs = throwError $ NumArgs 1 badArgs

isBoolean :: [LispVal] -> LispEval LispVal
isBoolean [LBool _] = return $ LBool True
isBoolean [_] = return $ LBool False
isBoolean badArgs = throwError $ NumArgs 1 badArgs

-- Opérations sur les chaînes
stringAppend :: [LispVal] -> LispEval LispVal
stringAppend [] = return $ LString ""
stringAppend strs = do
    strings <- mapM unpackString strs
    return . LString $ concat strings

stringLength :: [LispVal] -> LispEval LispVal
stringLength [LString s] = return . LNumber . toInteger $ length s
stringLength [badArg] = throwError $ TypeMismatch "string" badArg
stringLength badArgList = throwError $ NumArgs 1 badArgList

stringEq :: [LispVal] -> LispEval LispVal
stringEq [LString s1, LString s2] = return . LBool $ s1 == s2
stringEq [_, _] = throwError $ TypeMismatch "string" (LString "")
stringEq badArgList = throwError $ NumArgs 2 badArgList

-- Fonctions d'aide
unpackNum :: LispVal -> LispEval Integer
unpackNum (LNumber n) = return n
unpackNum notNum = throwError $ TypeMismatch "number" notNum

unpackBool :: LispVal -> LispEval Bool
unpackBool (LBool b) = return b
unpackBool notBool = throwError $ TypeMismatch "boolean" notBool

unpackString :: LispVal -> LispEval String
unpackString (LString s) = return s
unpackString notString = throwError $ TypeMismatch "string" notString