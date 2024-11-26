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
  , ("cons", PrimFunc cons)
  , ("car", PrimFunc car)
  , ("cdr", PrimFunc cdr)
  , ("null?", PrimFunc isNull)
  , ("append", PrimFunc append)
  , ("length", PrimFunc length')
  ]

numericAdd :: [Value] -> Eval Value
numericAdd [IntVal x, IntVal y] = return $ IntVal (x + y)
numericAdd _ = throwError "Invalid arguments to +"

numericSub :: [Value] -> Eval Value
numericSub [IntVal x, IntVal y] = return $ IntVal (x - y)
numericSub _ = throwError "Invalid arguments to -"

numericMul :: [Value] -> Eval Value
numericMul [IntVal x, IntVal y] = return $ IntVal (x * y)
numericMul _ = throwError "Invalid arguments to *"

numericDiv :: [Value] -> Eval Value
numericDiv [IntVal x, IntVal 0] = throwError "Division by zero"
numericDiv [IntVal x, IntVal y] = return $ IntVal (x `div` y)
numericDiv _ = throwError "Invalid arguments to div"

numericMod :: [Value] -> Eval Value
numericMod [IntVal x, IntVal 0] = throwError "Modulo by zero"
numericMod [IntVal x, IntVal y] = return $ IntVal (x `mod` y)
numericMod _ = throwError "Invalid arguments to mod"

eq :: [Value] -> Eval Value
eq [IntVal x, IntVal y] = return $ BoolVal (x == y)
eq [BoolVal x, BoolVal y] = return $ BoolVal (x == y)
eq _ = throwError "Invalid arguments to eq?"

lessThan :: [Value] -> Eval Value
lessThan [IntVal x, IntVal y] = return $ BoolVal (x < y)
lessThan _ = throwError "Invalid arguments to <"

greaterThan :: [Value] -> Eval Value
greaterThan [IntVal x, IntVal y] = return $ BoolVal (x > y)
greaterThan _ = throwError "Invalid arguments to >"

lessOrEqual :: [Value] -> Eval Value
lessOrEqual [IntVal x, IntVal y] = return $ BoolVal (x <= y)
lessOrEqual _ = throwError "Invalid arguments to <="

greaterOrEqual :: [Value] -> Eval Value
greaterOrEqual [IntVal x, IntVal y] = return $ BoolVal (x >= y)
greaterOrEqual _ = throwError "Invalid arguments to >="

notFunc :: [Value] -> Eval Value
notFunc [BoolVal x] = return $ BoolVal (not x)
notFunc _ = throwError "Invalid arguments to not"

cons :: [Value] -> Eval Value
cons [x, ListVal xs] = return $ ListVal (x:xs)
cons _ = throwError "Invalid arguments to cons"

car :: [Value] -> Eval Value
car [ListVal (x:_)] = return x
car _ = throwError "Invalid arguments to car"

cdr :: [Value] -> Eval Value
cdr [ListVal (_:xs)] = return $ ListVal xs
cdr _ = throwError "Invalid arguments to cdr"

isNull :: [Value] -> Eval Value
isNull [ListVal []] = return $ BoolVal True
isNull [ListVal _] = return $ BoolVal False
isNull _ = throwError "Invalid arguments to null?"

append :: [Value] -> Eval Value
append [ListVal xs, ListVal ys] = return $ ListVal (xs ++ ys)
append _ = throwError "Invalid arguments to append"

length' :: [Value] -> Eval Value
length' [ListVal xs] = return $ IntVal (fromIntegral $ length xs)
length' _ = throwError "Invalid arguments to length"
