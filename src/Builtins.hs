module Builtins (primitives) where

import Types
import Control.Monad.Except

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
  , ("not", PrimFunc notFunc)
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
  ]

-- Numeric operations
numericAdd :: [Value] -> Eval Value
numericAdd [] = throwError $ InvalidArguments "Wrong number of arguments"
numericAdd [_] = throwError $ InvalidArguments "Wrong number of arguments"
numericAdd vals = foldNumericOp (+) 0 vals

numericSub :: [Value] -> Eval Value
numericSub [] = throwError $ InvalidArguments "Invalid arguments to -"
numericSub [IntVal x] = return $ IntVal (-x)
numericSub (IntVal x : xs) = foldNumericOp (-) x xs
numericSub _ = throwError $ InvalidArguments "Invalid arguments to -"

numericMul :: [Value] -> Eval Value
numericMul vals = foldNumericOp (*) 1 vals

numericDiv :: [Value] -> Eval Value
numericDiv [] = throwError $ InvalidArguments "Invalid arguments to div"
numericDiv [IntVal x] = throwError $ InvalidArguments "Wrong number of arguments"
numericDiv (IntVal x : IntVal y : rest) = 
    if y == 0 
        then throwError DivisionByZero
        else foldNumericOp div x (IntVal y : rest)
numericDiv _ = throwError $ InvalidArguments "Invalid arguments to div"

numericMod :: [Value] -> Eval Value
numericMod [IntVal x, IntVal y] = if y == 0 then throwError DivisionByZero else return $ IntVal (mod x y)
numericMod _ = throwError $ InvalidArguments "Invalid arguments to mod"

foldNumericOp :: (Integer -> Integer -> Integer) -> Integer -> [Value] -> Eval Value
foldNumericOp op acc [] = return $ IntVal acc
foldNumericOp op acc (IntVal x : xs) = foldNumericOp op (acc `op` x) xs
foldNumericOp _ _ (v : _) = throwError $ TypeMismatch "Integer" (getType v)

-- Comparison operations
eq :: [Value] -> Eval Value
eq [x, y] = return $ BoolVal (x == y)
eq _ = throwError $ InvalidArguments "Invalid arguments to eq?"

lessThan :: [Value] -> Eval Value
lessThan [IntVal x, IntVal y] = return $ BoolVal (x < y)
lessThan _ = throwError $ InvalidArguments "Invalid arguments to <"

greaterThan :: [Value] -> Eval Value
greaterThan [IntVal x, IntVal y] = return $ BoolVal (x > y)
greaterThan _ = throwError $ InvalidArguments "Invalid arguments to >"

lessOrEqual :: [Value] -> Eval Value
lessOrEqual [IntVal x, IntVal y] = return $ BoolVal (x <= y)
lessOrEqual _ = throwError $ InvalidArguments "Invalid arguments to <="

greaterOrEqual :: [Value] -> Eval Value
greaterOrEqual [IntVal x, IntVal y] = return $ BoolVal (x >= y)
greaterOrEqual _ = throwError $ InvalidArguments "Invalid arguments to >="

notFunc :: [Value] -> Eval Value
notFunc [BoolVal x] = return $ BoolVal (not x)
notFunc _ = throwError $ InvalidArguments "Invalid arguments to not"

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
consFunc _ = throwError $ InvalidArguments "Invalid arguments to cons"

-- append: Concatenates two lists
appendFunc :: [Value] -> Eval Value
appendFunc [ListVal xs, ListVal ys] = return $ ListVal (xs ++ ys)
appendFunc [ListVal _, x] = throwError $ TypeMismatch "List" (getType x)
appendFunc [x, _] = throwError $ TypeMismatch "List" (getType x)
appendFunc _ = throwError $ InvalidArguments "Invalid arguments to append"

-- length: Returns the length of a list
lengthFunc :: [Value] -> Eval Value
lengthFunc [ListVal xs] = return $ IntVal (fromIntegral $ length xs)
lengthFunc [x] = throwError $ TypeMismatch "List" (getType x)
lengthFunc _ = throwError $ InvalidArguments "Invalid arguments to length"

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
