-- | The values of part 2 and every primitive operation on them.
--
-- The reference interpreter and the virtual machine represent user functions differently, so
-- 'Value' takes the type of a function as a parameter; everything else, from @+@ to @print@,
-- is defined once here, which makes both run the same semantics.
module Glados.Lang.Value
  ( Value (..),
    Builtin (..),
    Input,
    builtinNames,
    builtinByName,
    builtinName,
    typeName,
    display,
    repr,
    binary,
    unary,
    truth,
    index,
    slice,
    setIndex,
    elements,
    callBuiltin,
    builtinArity,
    describeArity,
    arityMessage,
  )
where

import Data.Char (isDigit, isSpace, toLower)
import Data.Foldable (toList)
import Data.List qualified as List
import Data.Ratio ((%))
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Glados.Lang.Pretty (floatLiteral)
import Glados.Lang.Syntax (BinOp (..), UnOp (..), binOpSymbol, binOps)

data Value f
  = VInt !Integer
  | VFloat !Double
  | VBool !Bool
  | VNone
  | VStr !String
  | -- | Lists are values: an assignment to an element makes a new list.
    VList !(Seq (Value f))
  | VFun !f
  | VBuiltin !Builtin

data Builtin
  = BPrint
  | BInput
  | BLen
  | BStr
  | BInt
  | BFloat
  | BRange
  | BAbs
  | BMin
  | BMax
  | -- | A built-in operator used as a function, as in @(+)@.
    BOperator !BinOp
  deriving (Eq, Show)

-- | The standard input not yet read.
type Input = String

builtinNames :: [(String, Builtin)]
builtinNames =
  [ ("print", BPrint),
    ("input", BInput),
    ("len", BLen),
    ("str", BStr),
    ("int", BInt),
    ("float", BFloat),
    ("range", BRange),
    ("abs", BAbs),
    ("min", BMin),
    ("max", BMax)
  ]
    <> [(binOpSymbol op, BOperator op) | op <- binOps]

builtinByName :: String -> Maybe Builtin
builtinByName name = lookup name builtinNames

builtinName :: Builtin -> String
builtinName b = case b of
  BOperator op -> binOpSymbol op
  _ -> maybe "?" fst (List.find ((== b) . snd) builtinNames)

typeName :: Value f -> String
typeName v = case v of
  VInt _ -> "int"
  VFloat _ -> "float"
  VBool _ -> "bool"
  VNone -> "NoneType"
  VStr _ -> "str"
  VList _ -> "list"
  VFun _ -> "function"
  VBuiltin _ -> "function"

-- | How @print@ and @str@ show a value; the names of functions come from the caller.
display :: (f -> String) -> Value f -> String
display name v = case v of
  VStr s -> s
  _ -> repr name v

-- | How a value is written inside a list: strings in quotes, as Python's @repr@.
repr :: (f -> String) -> Value f -> String
repr name v = case v of
  VInt n -> show n
  VFloat d -> floatLiteral d
  VBool True -> "True"
  VBool False -> "False"
  VNone -> "None"
  VStr s -> quote s
  VList items -> "[" <> List.intercalate ", " (map (repr name) (toList items)) <> "]"
  VFun f -> "<function " <> name f <> ">"
  VBuiltin (BOperator op) -> "<built-in operator " <> binOpSymbol op <> ">"
  VBuiltin b -> "<built-in function " <> builtinName b <> ">"

-- | Python's quoting: single quotes, unless the string holds one and no double quote.
quote :: String -> String
quote s = [q] <> concatMap escape s <> [q]
  where
    q = if '\'' `elem` s && '"' `notElem` s then '"' else '\''
    escape c = case c of
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\t' -> "\\t"
      '\r' -> "\\r"
      '\0' -> "\\x00"
      _ | c == q -> ['\\', c]
      _ -> [c]

-- | A condition: only a bool is true or false.
truth :: String -> Value f -> Either String Bool
truth construct v = case v of
  VBool b -> Right b
  _ -> Left (construct <> " needs a bool, not " <> article (typeName v))

article :: String -> String
article name = (if take 1 name `elem` ["a", "e", "i", "o", "u"] then "an " else "a ") <> name

unary :: UnOp -> Value f -> Either String (Value f)
unary op v = case (op, v) of
  (Neg, VInt n) -> Right (VInt (negate n))
  (Neg, VFloat d) -> Right (VFloat (negate d))
  (Neg, _) -> Left ("bad operand type for unary -: " <> typeName v)
  (Not, _) -> VBool . not <$> truth "not" v

binary :: BinOp -> Value f -> Value f -> Either String (Value f)
binary op a b = case op of
  Add -> case (a, b) of
    (VStr x, VStr y) -> Right (VStr (x <> y))
    (VList x, VList y) -> Right (VList (x <> y))
    _ -> arithmetic (\x y -> Right (x + y)) (\x y -> Right (x + y))
  Sub -> arithmetic (\x y -> Right (x - y)) (\x y -> Right (x - y))
  Mul -> case (a, b) of
    (VStr s, VInt n) -> VStr <$> repeatList n s
    (VInt n, VStr s) -> VStr <$> repeatList n s
    (VList xs, VInt n) -> VList . Seq.fromList <$> repeatList n (toList xs)
    (VInt n, VList xs) -> VList . Seq.fromList <$> repeatList n (toList xs)
    _ -> arithmetic (\x y -> Right (x * y)) (\x y -> Right (x * y))
  Div -> numeric (\x y -> if y == 0 then divisionByZero else Right (VFloat (x / y)))
  FloorDiv -> arithmetic (\x y -> if y == 0 then divisionByZero else Right (x `div` y)) (\x y -> if y == 0 then divisionByZero else Right (fst (floatDivMod x y)))
  Mod -> arithmetic (\x y -> if y == 0 then divisionByZero else Right (x `mod` y)) (\x y -> if y == 0 then divisionByZero else Right (snd (floatDivMod x y)))
  Pow -> power a b
  Eq -> VBool <$> equal a b
  Ne -> VBool . not <$> equal a b
  Lt -> VBool . (== LT) <$> compareValues op a b
  Le -> VBool . (/= GT) <$> compareValues op a b
  Gt -> VBool . (== GT) <$> compareValues op a b
  Ge -> VBool . (/= LT) <$> compareValues op a b
  where
    unsupported = Left ("unsupported operand types for " <> binOpSymbol op <> ": " <> typeName a <> " and " <> typeName b)
    -- Integers stay exact; with a float, both are floats.
    arithmetic onIntegers onDoubles = case (a, b) of
      (VInt x, VInt y) -> VInt <$> onIntegers x y
      _ -> numeric (\x y -> VFloat <$> onDoubles x y)
    numeric onDoubles = case (a, b) of
      (VInt _, VInt _) -> both
      (VInt _, VFloat _) -> both
      (VFloat _, VInt _) -> both
      (VFloat _, VFloat _) -> both
      _ -> unsupported
      where
        both = do
          x <- toDouble a
          y <- toDouble b
          onDoubles x y

divisionByZero :: Either String a
divisionByZero = Left "division by zero"

-- | Python's @//@ and @%@ on floats (CPython's float_divmod), for a divisor other than zero:
-- the remainder has the sign of the divisor.
floatDivMod :: Double -> Double -> (Double, Double)
floatDivMod x y =
  let m = fmod x y
      d = (x - m) / y
      (m', d')
        | m /= 0 = if (y < 0) /= (m < 0) then (m + y, d - 1) else (m, d)
        | otherwise = (copySign 0 y, d)
      quotient
        | d' /= 0 = let f = floorDouble d' in if d' - f > 0.5 then f + 1 else f
        | otherwise = copySign 0 (x / y)
   in (quotient, m')
  where
    copySign magnitude sign = if sign < 0 || isNegativeZero sign then negate magnitude else magnitude
    floorDouble v = if isNaN v || isInfinite v then v else fromInteger (floor v)

-- | C's fmod, computed exactly: the remainder of a division truncated toward zero.
fmod :: Double -> Double -> Double
fmod x y
  | isNaN x || isNaN y || isInfinite x = 0 / 0
  | isInfinite y = x
  | otherwise =
      let rx = toRational x
          ry = toRational y
          q = truncate (rx / ry) :: Integer
          r = fromRational (rx - ry * fromInteger q)
       in if r == 0 && (x < 0 || isNegativeZero x) then -0.0 else r

-- | @n@ copies one after the other, up to ten million elements.
repeatList :: Integer -> [a] -> Either String [a]
repeatList n xs
  | n > 0 && toInteger (length xs) * n > 10000000 = Left "the result of * would be too large"
  | otherwise = Right (concat (List.genericReplicate (max 0 n) xs))

-- | A number as a float; an integer beyond the floats' range is an error, not infinity.
toDouble :: Value f -> Either String Double
toDouble v = case v of
  VFloat d -> Right d
  VInt n ->
    let d = fromInteger n
     in if isInfinite d then Left "integer too large to convert to float" else Right d
  _ -> Left ("a number is needed, not " <> article (typeName v))

power :: Value f -> Value f -> Either String (Value f)
power a b = case (a, b) of
  (VInt x, VInt y)
    | y >= 0 ->
        if abs x > 1 && fromInteger y * logBase 2 (fromInteger (abs x) :: Double) > maxResultBits
          then Left "the result of ** would be too large"
          else Right (VInt (x ^ y))
    | x == 0 -> Left "zero cannot be raised to a negative power"
    | otherwise -> floats
  (VInt _, VFloat _) -> floats
  (VFloat _, VInt _) -> floats
  (VFloat _, VFloat _) -> floats
  _ -> Left ("unsupported operand types for **: " <> typeName a <> " and " <> typeName b)
  where
    floats = do
      x <- toDouble a
      y <- toDouble b
      floatPower x y
    floatPower x y
      | x == 0 && y < 0 = Left "zero cannot be raised to a negative power"
      | x < 0 && not (isNaN y || isInfinite y) && fromInteger (truncate y) /= y = Left "a negative number cannot be raised to a fractional power"
      | otherwise = Right (VFloat (x ** y))
    maxResultBits = 10000000

-- | Equality: numbers by value, an int and a float exactly; strings, bools, None and lists by
-- content; values of different types are different. Functions cannot be compared.
equal :: Value f -> Value f -> Either String Bool
equal a b = case (a, b) of
  (VInt x, VInt y) -> Right (x == y)
  (VInt x, VFloat y) -> Right (exactEqual x y)
  (VFloat x, VInt y) -> Right (exactEqual y x)
  (VFloat x, VFloat y) -> Right (x == y)
  (VBool x, VBool y) -> Right (x == y)
  (VNone, VNone) -> Right True
  (VStr x, VStr y) -> Right (x == y)
  (VList xs, VList ys)
    | Seq.length xs /= Seq.length ys -> Right False
    | otherwise -> and <$> traverse (uncurry equal) (zip (toList xs) (toList ys))
  _ | isFunction a || isFunction b -> Left "functions cannot be compared"
  _ -> Right False
  where
    exactEqual n d = not (isNaN d || isInfinite d) && toRational d == n % 1
    isFunction v = case v of
      VFun _ -> True
      VBuiltin _ -> True
      _ -> False

-- | Ordering of numbers (exactly, an int against a float), strings and lists.
compareValues :: BinOp -> Value f -> Value f -> Either String Ordering
compareValues op a b = case (a, b) of
  (VInt x, VInt y) -> Right (compare x y)
  (VInt x, VFloat y) -> mixed (toRational x) y id
  (VFloat x, VInt y) -> mixed (toRational y) x invert
  (VFloat x, VFloat y)
    | isNaN x || isNaN y -> Right nanOrdering
    | otherwise -> Right (compare x y)
  (VStr x, VStr y) -> Right (compare x y)
  (VList xs, VList ys) -> lexicographic (toList xs) (toList ys)
  _ -> Left ("'" <> binOpSymbol op <> "' is not supported between " <> article (typeName a) <> " and " <> article (typeName b))
  where
    -- Every comparison with NaN is false: an ordering that makes the operator false.
    nanOrdering = case op of
      Lt -> GT
      Le -> GT
      _ -> LT
    mixed exact d orient
      | isNaN d = Right nanOrdering
      | isInfinite d = Right (orient (if d > 0 then LT else GT))
      | otherwise = Right (orient (compare exact (toRational d)))
    invert o = case o of
      LT -> GT
      GT -> LT
      EQ -> EQ
    lexicographic xs ys = case (xs, ys) of
      ([], []) -> Right EQ
      ([], _) -> Right LT
      (_, []) -> Right GT
      (x : xs', y : ys') -> do
        same <- equal x y
        if same then lexicographic xs' ys' else compareValues op x y

-- | Python's position in a sequence: from the end when negative.
position :: Int -> Integer -> Maybe Int
position len i
  | i < 0 && negate i <= toInteger len = Just (len + fromInteger i)
  | i >= 0 && i < toInteger len = Just (fromInteger i)
  | otherwise = Nothing

index :: Value f -> Value f -> Either String (Value f)
index container i = case (container, i) of
  (VList xs, VInt n) -> maybe (outOfRange "list" (Seq.length xs) n) (\p -> maybe (outOfRange "list" (Seq.length xs) n) Right (Seq.lookup p xs)) (position (Seq.length xs) n)
  (VStr s, VInt n) -> case position (length s) n of
    Just p -> Right (VStr (take 1 (drop p s)))
    Nothing -> outOfRange "string" (length s) n
  (VList _, _) -> badIndex
  (VStr _, _) -> badIndex
  _ -> Left (article (typeName container) <> " cannot be indexed")
  where
    badIndex = Left ("an index must be an int, not " <> article (typeName i))

outOfRange :: String -> Int -> Integer -> Either String a
outOfRange what len i = Left ("index " <> show i <> " is out of range for a " <> what <> " of length " <> show len)

-- | @xs[lower:upper]@ with Python's rules: bounds are clamped, negative ones count from the end.
slice :: Value f -> Maybe (Value f) -> Maybe (Value f) -> Either String (Value f)
slice container lower upper = do
  lo <- bound lower
  hi <- bound upper
  case container of
    VList xs -> let (start, count) = range (Seq.length xs) lo hi in Right (VList (Seq.take count (Seq.drop start xs)))
    VStr s -> let (start, count) = range (length s) lo hi in Right (VStr (take count (drop start s)))
    _ -> Left (article (typeName container) <> " cannot be sliced")
  where
    bound b = case b of
      Nothing -> Right Nothing
      Just (VInt n) -> Right (Just n)
      Just VNone -> Right Nothing
      Just other -> Left ("a slice bound must be an int, not " <> article (typeName other))
    range len lo hi =
      let clamp n = max 0 (min (toInteger len) (if n < 0 then toInteger len + n else n))
          start = maybe 0 clamp lo
          end = maybe (toInteger len) clamp hi
       in (fromInteger start, fromInteger (max 0 (end - start)))

-- | The list with one element replaced.
setIndex :: Value f -> Value f -> Value f -> Either String (Value f)
setIndex container i v = case (container, i) of
  (VList xs, VInt n) -> case position (Seq.length xs) n of
    Just p -> Right (VList (Seq.update p v xs))
    Nothing -> outOfRange "list" (Seq.length xs) n
  (VList _, _) -> Left ("an index must be an int, not " <> article (typeName i))
  (VStr _, _) -> Left "a string cannot be changed: build a new one"
  _ -> Left (article (typeName container) <> " has no elements to assign")

-- | What a @for@ loop goes through: the elements of a list, the characters of a string.
elements :: Value f -> Either String [Value f]
elements v = case v of
  VList xs -> Right (toList xs)
  VStr s -> Right (map (VStr . pure) s)
  _ -> Left ("a for loop needs a list or a string, not " <> article (typeName v))

-- | The arity of a builtin: the least number of arguments, and the most if there is a limit.
builtinArity :: Builtin -> (Int, Maybe Int)
builtinArity b = case b of
  BPrint -> (0, Nothing)
  BInput -> (0, Just 1)
  BRange -> (1, Just 3)
  BMin -> (1, Nothing)
  BMax -> (1, Nothing)
  BOperator _ -> (2, Just 2)
  _ -> (1, Just 1)

describeArity :: (Int, Maybe Int) -> String
describeArity (least, most) = case most of
  Just m | m == least -> plural least
  Just m -> show least <> " to " <> plural m
  Nothing -> "at least " <> plural least
  where
    plural n = show n <> (if n == 1 then " argument" else " arguments")

-- | @f() takes 2 arguments (3 given)@; operators are named in parentheses.
arityMessage :: String -> (Int, Maybe Int) -> Int -> String
arityMessage name arity given = callee <> " takes " <> describeArity arity <> " (" <> show given <> " given)"
  where
    callee = if not (null name) && all (`elem` ("+-*/%<>=!&|^~?@$." :: String)) name then "(" <> name <> ")" else name <> "()"

-- | Runs a builtin, its arity checked by the caller: its value, what it printed, and the
-- input left.
callBuiltin :: (f -> String) -> Builtin -> [Value f] -> Input -> Either String (Value f, String, Input)
callBuiltin name builtin args input = case (builtin, args) of
  (BPrint, _) -> Right (VNone, unwords (map (display name) args) <> "\n", input)
  (BInput, _) -> case input of
    [] -> Left "input(): end of input"
    _ ->
      let (line, rest) = break (== '\n') input
       in Right (VStr (stripCarriageReturn line), concatMap (display name) args, drop 1 rest)
  (BLen, [v]) -> case v of
    VStr s -> pure' (VInt (toInteger (length s)))
    VList xs -> pure' (VInt (toInteger (Seq.length xs)))
    _ -> Left (article (typeName v) <> " has no length")
  (BStr, [v]) -> pure' (VStr (display name v))
  (BInt, [v]) -> pure' =<< toInt v
  (BFloat, [v]) -> pure' =<< toFloat v
  (BRange, _) -> pure' =<< rangeOf args
  (BAbs, [v]) -> case v of
    VInt n -> pure' (VInt (abs n))
    VFloat d -> pure' (VFloat (abs d))
    _ -> Left ("abs() needs a number, not " <> article (typeName v))
  (BMin, _) -> pure' =<< extreme LT "min" args
  (BMax, _) -> pure' =<< extreme GT "max" args
  (BOperator op, [a, b]) -> pure' =<< binary op a b
  _ -> Left (arityMessage (builtinName builtin) (builtinArity builtin) (length args))
  where
    pure' v = Right (v, "", input)
    stripCarriageReturn line = case reverse line of
      '\r' : rest -> reverse rest
      _ -> line

toInt :: Value f -> Either String (Value f)
toInt v = case v of
  VInt n -> Right (VInt n)
  VFloat d
    | isNaN d || isInfinite d -> Left ("cannot convert " <> floatLiteral d <> " to an int")
    | otherwise -> Right (VInt (truncate d))
  VStr s -> maybe (Left ("invalid literal for int(): " <> show s)) (Right . VInt) (parseInteger s)
  _ -> Left ("int() needs a number or a string, not " <> article (typeName v))

toFloat :: Value f -> Either String (Value f)
toFloat v = case v of
  VFloat d -> Right (VFloat d)
  VInt _ -> VFloat <$> toDouble v
  VStr s -> maybe (Left ("could not convert string to float: " <> show s)) (Right . VFloat) (parseFloat s)
  _ -> Left ("float() needs a number or a string, not " <> article (typeName v))

trim :: String -> String
trim = List.dropWhileEnd isSpace . dropWhile isSpace

-- | An optional sign then decimal digits, blanks around allowed, written by hand.
parseInteger :: String -> Maybe Integer
parseInteger text = case trim text of
  '-' : digits -> negate <$> unsigned digits
  '+' : digits -> unsigned digits
  digits -> unsigned digits
  where
    unsigned digits
      | not (null digits) && all isDigit digits = Just (decimalValue digits)
      | otherwise = Nothing

decimalValue :: String -> Integer
decimalValue = List.foldl' (\acc d -> acc * 10 + toInteger (fromEnum d - fromEnum '0')) 0

-- | A decimal float (digits, an optional fraction and exponent), or inf and nan, written by
-- hand: the exact value is rounded once to the nearest float.
parseFloat :: String -> Maybe Double
parseFloat text = case trim text of
  '-' : rest -> negate <$> magnitude rest
  '+' : rest -> magnitude rest
  rest -> magnitude rest
  where
    magnitude s
      | map toLower s `elem` ["inf", "infinity"] = Just (1 / 0)
      | map toLower s == "nan" = Just (0 / 0)
      | otherwise =
          let (whole, afterWhole) = span isDigit s
              (fraction, afterFraction) = case afterWhole of
                '.' : more -> span isDigit more
                _ -> ("", afterWhole)
           in if null whole && null fraction
                then Nothing
                else do
                  e <- exponentOf afterFraction
                  Just (exact (whole <> fraction) (e - toInteger (length fraction)))
    exponentOf s = case s of
      [] -> Just 0
      c : rest | c `elem` ("eE" :: String) -> signedDigits rest
      _ -> Nothing
    signedDigits s = case s of
      '-' : digits -> negate <$> digitsOnly digits
      '+' : digits -> digitsOnly digits
      digits -> digitsOnly digits
    digitsOnly digits
      | not (null digits) && all isDigit digits = Just (decimalValue digits)
      | otherwise = Nothing
    -- Far beyond the range of floats the result is known without computing 10 ^ scale.
    exact digits scale
      | mantissa == 0 = 0
      | scale + width > 400 = 1 / 0
      | scale + width < -400 = 0
      | scale >= 0 = fromRational (toRational (mantissa * 10 ^ scale))
      | otherwise = fromRational (mantissa % (10 ^ negate scale))
      where
        mantissa = decimalValue digits
        width = toInteger (length (dropWhile (== '0') digits))

-- | @range(stop)@, @range(start, stop)@ and @range(start, stop, step)@, as a list.
rangeOf :: [Value f] -> Either String (Value f)
rangeOf args = do
  bounds <- traverse integer args
  (start, stop, step) <- case bounds of
    [stop] -> Right (0, stop, 1)
    [start, stop] -> Right (start, stop, 1)
    [start, stop, step] -> Right (start, stop, step)
    _ -> Left (arityMessage "range" (builtinArity BRange) (length args))
  if step == 0
    then Left "range() step must not be zero"
    else
      let count = max 0 ((stop - start + step - signum step) `quot` step)
       in if count > maxRange
            then Left ("range() is limited to " <> show maxRange <> " elements")
            else Right (VList (Seq.fromList [VInt (start + k * step) | k <- [0 .. count - 1]]))
  where
    integer v = case v of
      VInt n -> Right n
      _ -> Left ("range() needs ints, not " <> article (typeName v))
    maxRange = 10000000

-- | @min@ or @max@ of the arguments, or of the elements of a single list argument.
extreme :: Ordering -> String -> [Value f] -> Either String (Value f)
extreme wanted name args = case args of
  [VList xs] -> pick (toList xs)
  _ -> pick args
  where
    pick values = case values of
      [] -> Left (name <> "() of an empty list")
      first : rest -> List.foldl' (\acc v -> acc >>= better v) (Right first) rest
    better v best = do
      o <- compareValues (if wanted == LT then Lt else Gt) v best
      Right (if o == wanted then v else best)
