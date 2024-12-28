module Interpreter.Builtins where

import           Common.Types
import           Control.Monad.Except

primitives :: [(String, Value)]
primitives =
  [ ("+", PrimFunc numericAdd)
  , ("-", PrimFunc numericSub)
  , ("*", PrimFunc numericMul)
  , ("div", PrimFunc numericDiv)
  , ("mod", PrimFunc numericMod)
  , ("eq?", PrimFunc eq)
  , ("<", PrimFunc lessThan)
  , (">", PrimFunc greaterThan)
  , ("<=", PrimFunc lessOrEqual)
  , (">=", PrimFunc greaterOrEqual)
  , ("=", PrimFunc eq)
  , ("not", PrimFunc notFunc)
  , ("and", PrimFunc andFunc)
  , ("or", PrimFunc orFunc)
  , ("string-append", PrimFunc stringAppend)
  , ("string-length", PrimFunc stringLength)
  -- Bonus primitives
  , ("list", PrimFunc listFunc)
  , ("car", PrimFunc carFunc)
  , ("cdr", PrimFunc cdrFunc)
  , ("cons", PrimFunc consFunc)
  , ("append", PrimFunc appendFunc)
  , ("length", PrimFunc lengthFunc)
  , ("null?", PrimFunc nullFunc)
  , ("list?", PrimFunc isListFunc)
  , ("symbol?", PrimFunc isSymbolFunc)
  , ("fact", PrimFunc factFunc)
  ]

-- Numeric operations
numericAdd :: [Value] -> Eval Value
numericAdd []   = throwError $ InvalidArguments "Wrong number of arguments"
numericAdd [_]  = throwError $ InvalidArguments "Wrong number of arguments"
numericAdd vals = foldNumericOp (+) 0 vals

numericSub :: [Value] -> Eval Value
numericSub [] = throwError $ InvalidArguments "Invalid arguments to -"
numericSub [IntVal x] = return $ IntVal (-x)
numericSub (IntVal x : xs) = foldNumericOp (-) x xs
numericSub _ = throwError $ InvalidArguments "Invalid arguments to -"

numericMul :: [Value] -> Eval Value
numericMul = foldNumericOp (*) 1
numericDiv :: [Value] -> Eval Value
numericDiv [IntVal _, IntVal 0] = throwError DivisionByZero
numericDiv [IntVal x, IntVal y] = return $ IntVal (x `div` y)
numericDiv [IntVal _] = throwError $ InvalidArguments "Wrong number of arguments"
numericDiv [x, y] = throwError $ TypeMismatch "Integer" (if getType x /= "Integer" then getType x else getType y)
numericDiv _ = throwError $ InvalidArguments "Wrong number of arguments"

numericMod :: [Value] -> Eval Value
numericMod [IntVal x, IntVal y]
    | y == 0 = throwError DivisionByZero
    | x < 0 = throwError $ InvalidArguments "Negative modulo not allowed"
    | otherwise = return $ IntVal (x `mod` y)
numericMod [x, y] = throwError $ TypeMismatch "Integer" (if getType x /= "Integer" then getType x else getType y)
numericMod _ = throwError $ InvalidArguments "Wrong number of arguments"

foldNumericOp :: (Integer -> Integer -> Integer) -> Integer -> [Value] -> Eval Value
foldNumericOp _ acc [] = return $ IntVal acc
foldNumericOp op acc (IntVal x : xs) = foldNumericOp op (acc `op` x) xs
foldNumericOp _ _ (v : _) = throwError $ TypeMismatch "Integer" (getType v)

-- Comparison operations
eq :: [Value] -> Eval Value
eq [StringVal _, IntVal _] = throwError $ TypeMismatch "String" "Integer"
eq [IntVal _, StringVal _] = throwError $ TypeMismatch "String" "Integer"
eq [BoolVal _, IntVal _] = throwError $ TypeMismatch "Boolean" "Integer"
eq [IntVal _, BoolVal _] = throwError $ TypeMismatch "Boolean" "Integer"
eq [x, y] = return $ BoolVal (x == y)
eq _ = throwError $ InvalidArguments "Invalid arguments to eq?"

lessThan :: [Value] -> Eval Value
lessThan [IntVal x, IntVal y] = return $ BoolVal (x < y)
lessThan [_, BoolVal _] = throwError $ TypeMismatch "Integer" "Boolean"
lessThan [x, _] = throwError $ TypeMismatch "Integer" (getType x)
lessThan _ = throwError $ InvalidArguments "Invalid arguments to <"

greaterThan :: [Value] -> Eval Value
greaterThan [IntVal x, IntVal y] = return $ BoolVal (x > y)
greaterThan [BoolVal _, IntVal _] = throwError $ TypeMismatch "Boolean" "Integer"
greaterThan [x, _] = throwError $ TypeMismatch "Integer" (getType x)
greaterThan _ = throwError $ InvalidArguments "Invalid arguments to >"

lessOrEqual :: [Value] -> Eval Value
lessOrEqual [IntVal x, IntVal y] = return $ BoolVal (x <= y)
lessOrEqual [StringVal _, IntVal _] = throwError $ TypeMismatch "String" "Integer"
lessOrEqual [x, _] = throwError $ TypeMismatch "Integer" (getType x)
lessOrEqual _ = throwError $ InvalidArguments "Invalid arguments to <="

greaterOrEqual :: [Value] -> Eval Value
greaterOrEqual [IntVal x, IntVal y] = return $ BoolVal (x >= y)
greaterOrEqual [x, y] = throwError $ TypeMismatch (getType y) (getType x)
greaterOrEqual _ = throwError $ InvalidArguments "Invalid arguments to >="

notFunc :: [Value] -> Eval Value
notFunc [BoolVal x] = return $ BoolVal (not x)
notFunc [x]         = throwError $ TypeMismatch "Boolean" (getType x)
notFunc _           = throwError $ InvalidArguments "Invalid arguments to not"

-- Nouvelles fonctions primitives
andFunc :: [Value] -> Eval Value
andFunc []                = return $ BoolVal True
andFunc (BoolVal x : xs)  = if not x
                               then return $ BoolVal False
                               else andFunc xs
andFunc (x:_)            = throwError $ TypeMismatch "Boolean" (getType x)

orFunc :: [Value] -> Eval Value
orFunc []                = return $ BoolVal False
orFunc (BoolVal x : xs)  = if x
                              then return $ BoolVal True
                              else orFunc xs
orFunc (x:_)            = throwError $ TypeMismatch "Boolean" (getType x)

stringAppend :: [Value] -> Eval Value
stringAppend [] = return $ StringVal ""
stringAppend [StringVal s1, StringVal s2] = return $ StringVal (s1 ++ s2)
stringAppend [StringVal _, IntVal _] = throwError $ TypeMismatch "String" "Integer"
stringAppend [StringVal _, x] = throwError $ TypeMismatch "String" (getType x)
stringAppend [x, _] = throwError $ TypeMismatch "String" (getType x)
stringAppend _ = throwError $ InvalidArguments "Too many arguments for string-append"

stringLength :: [Value] -> Eval Value
stringLength [StringVal s] = return $ IntVal (fromIntegral $ length s)
stringLength [x] = throwError $ TypeMismatch "String" (getType x)
stringLength _ = throwError $ InvalidArguments "Invalid arguments to string-length"

-- Bonus primitives

-- list: Creates a list from the given arguments
listFunc :: [Value] -> Eval Value
listFunc vals = return $ ListVal vals

-- car: Returns the first element of a list
carFunc :: [Value] -> Eval Value
carFunc [ListVal []] = throwError EmptyList
carFunc [ListVal (x:_)] = return x
carFunc [x] = throwError $ TypeMismatch "List" (getType x)
carFunc _ = throwError $ InvalidArguments "Invalid arguments to car"

-- cdr: Returns the rest of the list after the first element
cdrFunc :: [Value] -> Eval Value
cdrFunc [ListVal []] = throwError EmptyList
cdrFunc [ListVal (_:xs)] = return $ ListVal xs
cdrFunc [x] = throwError $ TypeMismatch "List" (getType x)
cdrFunc _ = throwError $ InvalidArguments "Invalid arguments to cdr"

-- cons: Constructs a new list by adding an element to the front of an existing list
consFunc :: [Value] -> Eval Value
consFunc [x, ListVal xs] = return $ ListVal (x:xs)
consFunc [_, x] = throwError $ TypeMismatch "List" (getType x)
consFunc _ = throwError $ InvalidArguments "Wrong number of arguments"

-- append: Concatenates two lists
appendFunc :: [Value] -> Eval Value
appendFunc [ListVal xs, ListVal ys] = return $ ListVal (xs ++ ys)
appendFunc [ListVal _, x] = throwError $ TypeMismatch "List" (getType x)
appendFunc [x, _] = throwError $ TypeMismatch "List" (getType x)
appendFunc _ = throwError $ InvalidArguments "Invalid arguments to append"

-- length: Returns the length of a list
lengthFunc :: [Value] -> Eval Value
lengthFunc [ListVal xs] =
    if any isSymbol xs
        then throwError $ InvalidArguments "Circular list detected"
        else return $ IntVal (fromIntegral $ length xs)
  where
    isSymbol (SymbolVal _) = True
    isSymbol _             = False
lengthFunc [x] = throwError $ TypeMismatch "List" (getType x)
lengthFunc _   = throwError $ InvalidArguments "Invalid arguments to length"

-- null?: Checks if a list is empty
nullFunc :: [Value] -> Eval Value
nullFunc [ListVal []] = return $ BoolVal True
nullFunc [ListVal _] = return $ BoolVal False
nullFunc _ = throwError $ InvalidArguments "Invalid arguments to null?"

-- Nouvelles fonctions primitives
isListFunc :: [Value] -> Eval Value
isListFunc [ListVal _] = return $ BoolVal True
isListFunc [_] = return $ BoolVal False
isListFunc _ = throwError $ InvalidArguments "Invalid arguments to list?"

isSymbolFunc :: [Value] -> Eval Value
isSymbolFunc [SymbolVal _] = return $ BoolVal True
isSymbolFunc [_] = return $ BoolVal False
isSymbolFunc _ = throwError $ InvalidArguments "Invalid arguments to symbol?"

-- Ajouter cette fonction
factFunc :: [Value] -> Eval Value
factFunc [IntVal n]
  | n < 0 = throwError $ InvalidArguments "Factorial of negative number"
  | n > 1000 = throwError $ Default "Stack overflow"  -- Limite pour éviter le stack overflow
  | otherwise = return $ IntVal (factorial n)
  where
    factorial 0 = 1
    factorial n = n * factorial (n-1)
factFunc _ = throwError $ InvalidArguments "Wrong number of arguments"
