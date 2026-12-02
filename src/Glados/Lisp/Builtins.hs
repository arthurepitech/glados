-- | The procedures part 1 starts with, as Chez Scheme defines them: the subject's @+ - * div
-- mod < eq?@, the other comparisons, @not@, the pair and list operations, @display@ and
-- @write@.
module Glados.Lisp.Builtins
  ( builtins,
    callBuiltin,
    Effect (..),
    identical,
    truthy,
  )
where

import Data.List qualified as List
import Data.Maybe (isJust)
import Glados.Lisp.Core (Arity (..), Procedure (..), Value (..))
import Glados.Lisp.Error (LispError (..))
import Glados.Lisp.Printer (display, write)

-- | What a call did: its value, the next free identity once its pairs are allocated, and what
-- it printed.
data Effect = Effect
  { effectValue :: !Value,
    effectNext :: !Int,
    effectOutput :: !String
  }

-- | Every builtin with its arity, as the initial global variables.
builtins :: [(String, Arity)]
builtins =
  [ ("+", Arity 0 Nothing),
    ("-", Arity 1 Nothing),
    ("*", Arity 0 Nothing),
    ("div", Arity 2 (Just 2)),
    ("mod", Arity 2 (Just 2)),
    ("<", Arity 1 Nothing),
    (">", Arity 1 Nothing),
    ("<=", Arity 1 Nothing),
    (">=", Arity 1 Nothing),
    ("=", Arity 1 Nothing),
    ("eq?", Arity 2 (Just 2)),
    ("not", Arity 1 (Just 1)),
    ("car", Arity 1 (Just 1)),
    ("cdr", Arity 1 (Just 1)),
    ("cons", Arity 2 (Just 2)),
    ("list", Arity 0 Nothing),
    ("null?", Arity 1 (Just 1)),
    ("pair?", Arity 1 (Just 1)),
    ("list?", Arity 1 (Just 1)),
    ("length", Arity 1 (Just 1)),
    ("display", Arity 1 (Just 2)),
    ("write", Arity 1 (Just 2)),
    ("newline", Arity 0 (Just 1))
  ]

-- | Calls a builtin whose arity the caller has checked, with the next free identity.
callBuiltin :: String -> [Value] -> Int -> Either LispError Effect
callBuiltin name args next = case (name, args) of
  ("+", _) -> result . Int . sum <$> numbers "+" args
  ("*", _) -> result . Int . product <$> numbers "*" args
  ("-", _) ->
    numbers "-" args >>= \case
      [n] -> Right (result (Int (negate n)))
      n : rest -> Right (result (Int (List.foldl' (-) n rest)))
      [] -> arityError
  ("div", [a, b]) -> result . Int . fst <$> euclidean "div" a b
  ("mod", [a, b]) -> result . Int . snd <$> euclidean "mod" a b
  ("<", _) -> result . Bool . ordered (<) <$> reals "<" args
  (">", _) -> result . Bool . ordered (>) <$> reals ">" args
  ("<=", _) -> result . Bool . ordered (<=) <$> reals "<=" args
  (">=", _) -> result . Bool . ordered (>=) <$> reals ">=" args
  ("=", _) -> result . Bool . ordered (==) <$> numbers "=" args
  ("eq?", [a, b]) -> Right (result (Bool (identical a b)))
  ("not", [v]) -> Right (result (Bool (not (truthy v))))
  ("car", [v]) -> case v of
    Pair _ first _ -> Right (result first)
    _ -> notAPair "car" v
  ("cdr", [v]) -> case v of
    Pair _ _ rest -> Right (result rest)
    _ -> notAPair "cdr" v
  ("cons", [a, b]) -> Right (Effect (Pair next a b) (next + 1) "")
  ("list", _) -> Right (Effect (foldr (\(i, v) rest -> Pair i v rest) Nil (zip [next ..] args)) (next + length args) "")
  ("null?", [v]) -> Right (result (Bool (isNil v)))
  ("pair?", [v]) -> Right (result (Bool (isPair v)))
  ("list?", [v]) -> Right (result (Bool (isJust (properLength v))))
  ("length", [v]) -> case properLength v of
    Just n -> Right (result (Int n))
    Nothing -> Left (LispError (Just "length") (write v <> " is not a proper list"))
  ("display", [v]) -> Right (Effect Void next (display v))
  ("display", [_, port]) -> notAPort "display" port
  ("write", [v]) -> Right (Effect Void next (write v))
  ("write", [_, port]) -> notAPort "write" port
  ("newline", []) -> Right (Effect Void next "\n")
  ("newline", [port]) -> notAPort "newline" port
  _ -> arityError
  where
    result value = Effect value next ""
    arityError = Left (LispError Nothing ("incorrect number of arguments " <> show (length args) <> " to #<procedure " <> name <> ">"))
    isNil Nil = True
    isNil _ = False
    isPair Pair {} = True
    isPair _ = False

-- | Chez's @eq?@: integers, booleans, symbols and the empty list by value; pairs, strings and
-- procedures by identity, the empty string being a single object.
identical :: Value -> Value -> Bool
identical a b = case (a, b) of
  (Int x, Int y) -> x == y
  (Bool x, Bool y) -> x == y
  (Symbol x, Symbol y) -> x == y
  (Str i s, Str j t) -> (null s && null t) || (not (null s) && i == j)
  (Nil, Nil) -> True
  (Pair i _ _, Pair j _ _) -> i == j
  (Procedure (Builtin x _), Procedure (Builtin y _)) -> x == y
  (Procedure (Closure i _ _), Procedure (Closure j _ _)) -> i == j
  (Void, Void) -> True
  _ -> False

-- | The number of elements of a proper list.
properLength :: Value -> Maybe Integer
properLength = go 0
  where
    go !n v = case v of
      Nil -> Just n
      Pair _ _ rest -> go (n + 1) rest
      _ -> Nothing

-- | Everything but @#f@ is true.
truthy :: Value -> Bool
truthy (Bool False) = False
truthy _ = True

numbers :: String -> [Value] -> Either LispError [Integer]
numbers who = traverse number
  where
    number (Int n) = Right n
    number v = Left (LispError (Just who) (write v <> " is not a number"))

reals :: String -> [Value] -> Either LispError [Integer]
reals who = traverse real
  where
    real (Int n) = Right n
    real v = Left (LispError (Just who) (write v <> " is not a real number"))

ordered :: (Integer -> Integer -> Bool) -> [Integer] -> Bool
ordered relation values = and (zipWith relation values (drop 1 values))

-- | R6RS division: the remainder is never negative, @n = d * q + r@ with @0 <= r < |d|@. Chez
-- checks the divisor first.
euclidean :: String -> Value -> Value -> Either LispError (Integer, Integer)
euclidean who a b = case (a, b) of
  (_, Int 0) -> undefinedFor b
  (Int n, Int d) ->
    let r = n `mod` abs d
     in Right ((n - r) `quot` d, r)
  (_, Int _) -> undefinedFor a
  _ -> undefinedFor b
  where
    undefinedFor v = Left (LispError (Just who) ("undefined for " <> write v))

notAPair :: String -> Value -> Either LispError a
notAPair who v = Left (LispError (Just who) (write v <> " is not a pair"))

notAPort :: String -> Value -> Either LispError a
notAPort who v = Left (LispError (Just who) (write v <> " is not a textual output port"))
