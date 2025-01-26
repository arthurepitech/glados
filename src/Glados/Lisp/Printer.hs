-- | How part 1 prints values: 'write', as Chez Scheme writes a result (@(quote a)@ is not
-- abbreviated), and 'display', which writes strings without quotes.
module Glados.Lisp.Printer
  ( write,
    display,
    writeDatum,
  )
where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord, toUpper)
import Data.List qualified as List
import Glados.Lisp.Core (Lambda (..), Procedure (..), Value (..))
import Glados.Lisp.Datum (Datum (..))
import Numeric (showHex)

data Mode = Write | Display
  deriving (Eq)

write :: Value -> String
write value = render Write value ""

display :: Value -> String
display value = render Display value ""

-- | A datum as Chez writes it, for the forms quoted in syntax errors.
writeDatum :: Datum -> String
writeDatum d = renderDatum d ""

render :: Mode -> Value -> ShowS
render mode value = case value of
  Int n -> shows n
  Bool True -> showString "#t"
  Bool False -> showString "#f"
  Symbol name -> writeSymbol name
  Str _ text
    | mode == Display -> showString text
    | otherwise -> quoteString text
  Nil -> showString "()"
  Pair _ first rest -> showChar '(' . render mode first . renderTail rest
  Procedure (Builtin name _) -> showString "#<procedure " . showString name . showChar '>'
  Procedure (Closure _ lambda _) -> case lambdaName lambda of
    Just name -> showString "#<procedure " . showString name . showChar '>'
    Nothing -> showString "#<procedure>"
  Void -> showString "#<void>"
  where
    renderTail rest = case rest of
      Nil -> showChar ')'
      Pair _ first more -> showChar ' ' . render mode first . renderTail more
      other -> showString " . " . render mode other . showChar ')'

renderDatum :: Datum -> ShowS
renderDatum d = case d of
  DInt n -> shows n
  DBool True -> showString "#t"
  DBool False -> showString "#f"
  DSymbol name -> writeSymbol name
  DString text -> quoteString text
  DList items tailEnd ->
    showChar '('
      . foldr (.) id (zipWith (\i item -> (if i == (0 :: Int) then id else showChar ' ') . renderDatum item) [0 ..] items)
      . maybe id (\t -> showString " . " . renderDatum t) tailEnd
      . showChar ')'

quoteString :: String -> ShowS
quoteString text = showChar '"' . foldr ((.) . escape) id text . showChar '"'
  where
    escape c = case c of
      '"' -> showString "\\\""
      '\\' -> showString "\\\\"
      '\n' -> showString "\\n"
      '\t' -> showString "\\t"
      '\r' -> showString "\\r"
      '\a' -> showString "\\a"
      '\b' -> showString "\\b"
      '\v' -> showString "\\v"
      '\f' -> showString "\\f"
      _
        | ord c < 0x20 || ord c == 0x7F -> hexEscape c
        | otherwise -> showChar c

-- | @\\x7F;@: Chez's escape for a character, in upper case hexadecimal.
hexEscape :: Char -> ShowS
hexEscape c = showString "\\x" . showString (map toUpper (showHex (ord c) "")) . showChar ';'

-- | A symbol reads back as itself when it is an identifier of R6RS; otherwise Chez escapes its
-- first character, so that @1+@ is written @\\x31;+@.
writeSymbol :: String -> ShowS
writeSymbol name = case name of
  c : rest | not (isIdentifier name) -> hexEscape c . showString rest
  _ -> showString name
  where
    isIdentifier text = case text of
      "+" -> True
      "-" -> True
      "..." -> True
      '-' : '>' : rest -> all subsequent rest
      c : rest -> initial c && all subsequent rest
      [] -> False
    initial c = isAsciiLower c || isAsciiUpper c || c `List.elem` ("!$%&*/:<=>?^_~" :: String) || ord c > 0x7F
    subsequent c = initial c || isDigit c || c `List.elem` ("+-.@" :: String)
