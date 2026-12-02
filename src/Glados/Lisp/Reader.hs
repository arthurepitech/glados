-- | The reader of part 1: S-expressions from text, one at a time, written by hand.
--
-- It reads like Chez Scheme for what GLaDOS supports: integers, booleans, symbols, strings,
-- proper and dotted lists in parentheses or brackets, @'@ for quote, and the three kinds of
-- comments. Syntax Chez reads but GLaDOS does not evaluate (other numbers, characters,
-- vectors, quasiquote) is refused with 'Unsupported' rather than misread as a symbol.
module Glados.Lisp.Reader
  ( ReadError (..),
    Context (..),
    readDatum,
    readAll,
    describeReadError,
  )
where

import Data.Char (digitToInt, isAlpha, isDigit, isHexDigit, isSpace, toLower)
import Data.List qualified as List
import Glados.Lisp.Datum (Datum (..), dotted, list)

-- | What the reader was in the middle of when the text ended.
data Context = InList | InString | InQuote | InBlockComment | InDatumComment | InBoolean
  deriving (Eq, Show)

data ReadError
  = UnexpectedEof !Context
  | UnexpectedClose
  | ListClosedBy !Char
  | UnexpectedDot
  | DotAfterDottedTail
  | NothingAfterDot
  | ExtraAfterDot
  | InvalidSharp !Char
  | InvalidBoolean !String
  | InvalidBooleanDelimiter !Char
  | InvalidEscape !Char
  | InvalidHexEscape !Char
  | Unsupported !String
  deriving (Eq, Show)

-- | Chez Scheme's wording, without its "Exception in read: " prefix.
describeReadError :: ReadError -> String
describeReadError err = case err of
  UnexpectedEof context -> "unexpected end-of-file reading " <> contextName context
  UnexpectedClose -> "unexpected close parenthesis"
  ListClosedBy ')' -> "bracketed list terminated by parenthesis"
  ListClosedBy _ -> "parenthesized list terminated by bracket"
  UnexpectedDot -> "unexpected dot (.)"
  DotAfterDottedTail -> "unexpected dot"
  NothingAfterDot -> "expected one item after dot (.)"
  ExtraAfterDot -> "more than one item found after dot (.)"
  InvalidSharp c -> "invalid sharp-sign prefix #" <> [c]
  InvalidBoolean text -> "invalid boolean #" <> text
  InvalidBooleanDelimiter c -> "invalid delimiter " <> [c] <> " for boolean"
  InvalidEscape c -> "invalid string character \\" <> [c]
  InvalidHexEscape c -> "invalid character " <> [c] <> " in string hex escape"
  Unsupported what -> what <> " is not supported by GLaDOS"
  where
    contextName context = case context of
      InList -> "list"
      InString -> "string"
      InQuote -> "quote"
      InBlockComment -> "block comment"
      InDatumComment -> "s-expression comment"
      InBoolean -> "boolean"

-- | The next datum and the text after it, 'Nothing' when only blanks and comments remain.
-- Like Chez's @read@, a closing parenthesis or bracket with nothing open is skipped.
readDatum :: String -> Either ReadError (Maybe (Datum, String))
readDatum input =
  skipAtmosphere input >>= \case
    [] -> Right Nothing
    c : rest | isCloser c -> readDatum rest
    '.' : rest | startsWithDelimiter rest -> Left UnexpectedDot
    text -> Just <$> datum InQuote text

-- | Every datum of the text, or the first error.
readAll :: String -> Either ReadError [Datum]
readAll input =
  readDatum input >>= \case
    Nothing -> Right []
    Just (d, rest) -> (d :) <$> readAll rest

-- | Skips blanks and comments, including a datum commented out with @#;@.
skipAtmosphere :: String -> Either ReadError String
skipAtmosphere text = case text of
  c : rest | isSpace c -> skipAtmosphere rest
  ';' : rest -> skipAtmosphere (dropWhile (/= '\n') rest)
  '#' : '|' : rest -> blockComment (1 :: Int) rest >>= skipAtmosphere
  '#' : ';' : rest -> do
    afterBlanks <- skipAtmosphere rest
    if null afterBlanks
      then Left (UnexpectedEof InDatumComment)
      else datum InDatumComment afterBlanks >>= skipAtmosphere . snd
  _ -> Right text
  where
    blockComment depth chars = case chars of
      [] -> Left (UnexpectedEof InBlockComment)
      '|' : '#' : rest
        | depth == 1 -> Right rest
        | otherwise -> blockComment (depth - 1) rest
      '#' : '|' : rest -> blockComment (depth + 1) rest
      _ : rest -> blockComment depth rest

-- | A datum that must be there: the text starts with no blank. The context names what the
-- reader was reading when the text ends before the datum.
datum :: Context -> String -> Either ReadError (Datum, String)
datum context text = case text of
  [] -> Left (UnexpectedEof context)
  '(' : rest -> listItems ')' [] rest
  '[' : rest -> listItems ']' [] rest
  c : _ | isCloser c -> Left UnexpectedClose
  '\'' : rest -> quoted rest
  '`' : _ -> Left (Unsupported "quasiquote (`)")
  ',' : _ -> Left (Unsupported "unquote (,)")
  '"' : rest -> stringLiteral [] rest
  '#' : rest -> sharp rest
  _ -> atom text

quoted :: String -> Either ReadError (Datum, String)
quoted text = do
  rest <- skipAtmosphere text
  (d, after) <- datum InQuote rest
  Right (list [DSymbol "quote", d], after)

-- | The items of a list up to its closing character, a dotted tail included.
listItems :: Char -> [Datum] -> String -> Either ReadError (Datum, String)
listItems close acc text = do
  rest <- skipAtmosphere text
  case rest of
    [] -> Left (UnexpectedEof InList)
    c : after
      | c == close -> Right (list (reverse acc), after)
      | isCloser c -> Left (ListClosedBy c)
    '.' : after | startsWithDelimiter after -> if null acc then Left UnexpectedDot else dottedTail after
    _ -> do
      (item, after) <- datum InList rest
      listItems close (item : acc) after
  where
    dottedTail after = do
      start <- skipAtmosphere after
      case start of
        [] -> Left (UnexpectedEof InList)
        c : _ | isCloser c -> Left NothingAfterDot
        '.' : more | startsWithDelimiter more -> Left UnexpectedDot
        _ -> do
          (tailEnd, afterTail) <- datum InList start
          end <- skipAtmosphere afterTail
          case end of
            [] -> Left (UnexpectedEof InList)
            c : afterClose
              | c == close -> Right (dotted (reverse acc) tailEnd, afterClose)
              | isCloser c -> Left (ListClosedBy c)
            '.' : more | startsWithDelimiter more -> Left DotAfterDottedTail
            _ -> Left ExtraAfterDot

stringLiteral :: String -> String -> Either ReadError (Datum, String)
stringLiteral acc text = case text of
  [] -> Left (UnexpectedEof InString)
  '"' : rest -> Right (DString (reverse acc), rest)
  '\\' : rest -> escape rest
  c : rest -> stringLiteral (c : acc) rest
  where
    escape chars = case chars of
      [] -> Left (UnexpectedEof InString)
      'x' : rest -> hexEscape rest
      c : rest -> case lookup c simpleEscapes of
        Just decoded -> stringLiteral (decoded : acc) rest
        Nothing
          | isSpace c -> lineContinuation (c : rest)
          | otherwise -> Left (InvalidEscape c)
    hexEscape chars =
      let (digits, rest) = span isHexDigit chars
          code = digitsValue 16 digits
       in case rest of
            [] -> Left (UnexpectedEof InString)
            ';' : after
              | code <= 0x10FFFF -> stringLiteral (toEnum (fromInteger code) : acc) after
              | otherwise -> Left (InvalidHexEscape ';')
            c : _ -> Left (InvalidHexEscape c)
    -- A backslash, blanks, a newline and the next line's indentation stand for nothing.
    lineContinuation chars =
      case dropWhile isLineBlank chars of
        '\n' : next -> stringLiteral acc (dropWhile isLineBlank next)
        _ -> Left (InvalidEscape ' ')
    isLineBlank c = isSpace c && c /= '\n'

simpleEscapes :: [(Char, Char)]
simpleEscapes =
  [ ('n', '\n'),
    ('t', '\t'),
    ('r', '\r'),
    ('a', '\a'),
    ('b', '\b'),
    ('v', '\v'),
    ('f', '\f'),
    ('"', '"'),
    ('\\', '\\')
  ]

-- | What follows @#@ where a datum starts. Comments were skipped before.
sharp :: String -> Either ReadError (Datum, String)
sharp text = case text of
  [] -> Left (UnexpectedEof InQuote)
  c : rest
    | toLower c == 't' -> boolean True "rue" [c] rest
    | toLower c == 'f' -> boolean False "alse" [c] rest
    | c == '(' -> Left (Unsupported "a vector #(...)")
    | c == '\\' -> Left (Unsupported "a character #\\")
    | c `elem` ("'`," :: String) -> Left (Unsupported ("the syntax #" <> [c]))
    | c == '!' -> Left (Unsupported ("#" <> takeWhile (not . isDelimiter) text))
    | c `elem` ("xXbBoOdDeEiI" :: String) -> Left (Unsupported ("the number #" <> takeWhile (not . isDelimiter) text))
    | otherwise -> Left (InvalidSharp c)

-- | @#t@ or @#true@ (in any case), checked letter by letter as Chez does.
boolean :: Bool -> String -> String -> String -> Either ReadError (Datum, String)
boolean value word seen text = case text of
  c : _ | isDelimiter c -> Right (DBool value, text)
  [] -> Right (DBool value, text)
  c : _ | not (isAlpha c) -> Left (InvalidBooleanDelimiter c)
  _ -> spelled word (reverse seen) text
  where
    spelled expected acc chars = case (expected, chars) of
      ([], []) -> Right (DBool value, [])
      ([], c : _)
        | isDelimiter c -> Right (DBool value, chars)
        | otherwise -> Left (InvalidBooleanDelimiter c)
      (_ : _, []) -> Left (UnexpectedEof InBoolean)
      (e : more, c : rest)
        | toLower c == e -> spelled more (c : acc) rest
        | otherwise -> Left (InvalidBoolean (reverse (c : acc)))

-- | An integer or a symbol.
atom :: String -> Either ReadError (Datum, String)
atom text
  | Just n <- integerLiteral token = Right (DInt n, rest)
  | looksLikeNumber token = Left (Unsupported ("the number " <> token))
  | any (`elem` ("|\\" :: String)) token = Left (Unsupported ("the symbol " <> token))
  | otherwise = Right (DSymbol token, rest)
  where
    (token, rest) = break isDelimiter text

-- | A signed integer in base 10, parsed digit by digit.
integerLiteral :: String -> Maybe Integer
integerLiteral token = case token of
  '-' : digits -> negate <$> decimal digits
  '+' : digits -> decimal digits
  digits -> decimal digits
  where
    decimal digits
      | not (null digits) && all isDigit digits = Just (digitsValue 10 digits)
      | otherwise = Nothing

-- | The value of digits valid in a base up to 16.
digitsValue :: Integer -> String -> Integer
digitsValue base = List.foldl' (\acc d -> acc * base + toInteger (digitToInt d)) 0

-- | Decimals, exponents, fractions, infinities and NaNs: numbers to Chez, not symbols.
looksLikeNumber :: String -> Bool
looksLikeNumber token = token `elem` ["+inf.0", "-inf.0", "+nan.0", "-nan.0"] || real (dropSign token)
  where
    dropSign ('+' : rest) = rest
    dropSign ('-' : rest) = rest
    dropSign rest = rest
    real chars = case span isDigit chars of
      ([], '.' : afterDot) -> fraction afterDot
      ([], _) -> False
      (_, rest) -> case rest of
        [] -> False
        '/' : denominator -> not (null denominator) && all isDigit denominator
        '.' : afterDot -> exponentPart (dropWhile isDigit afterDot)
        _ -> exponentPart rest
    fraction chars = case span isDigit chars of
      ([], _) -> False
      (_, rest) -> exponentPart rest
    exponentPart chars = case chars of
      [] -> True
      e : rest | e `elem` ("eE" :: String) -> case dropSign rest of
        digits@(_ : _) -> all isDigit digits
        [] -> False
      _ -> False

isCloser :: Char -> Bool
isCloser c = c == ')' || c == ']'

isDelimiter :: Char -> Bool
isDelimiter c = isSpace c || c `elem` ("()[]\";#'`," :: String)

startsWithDelimiter :: String -> Bool
startsWithDelimiter [] = True
startsWithDelimiter (c : _) = isDelimiter c
