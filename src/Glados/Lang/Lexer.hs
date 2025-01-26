-- | The lexer of part 2, written by hand: text to tokens, then the layout.
--
-- Blocks are made by indentation, as in Python: the layout pass turns line breaks and changes
-- of indentation into 'TNewline', 'TIndent' and 'TDedent'. The language is not line oriented:
-- a line break inside brackets, after an operator, a comma, @=@ or a keyword that cannot end a
-- statement, or after a backslash, continues the line, so any expression can be split over
-- several lines.
module Glados.Lang.Lexer
  ( tokenize,
    isOperatorChar,
  )
where

import Control.Applicative ((<|>))
import Data.Char (digitToInt, isAlpha, isAlphaNum, isDigit)
import Data.List qualified as List
import Data.Ratio ((%))
import Glados.Lang.Position (LangError (..), Pos (..), Stage (..))
import Glados.Lang.Token (Located (..), Token (..), keywords)

-- | A token, or a line break followed by a line of content indented by so many spaces.
data Raw = RawToken !Located | RawBreak !Int !Pos

tokenize :: String -> Either LangError [Located]
tokenize source = scanFirstLine source >>= layout

lexError :: Pos -> String -> Either LangError a
lexError pos message = Left (LangError SyntaxStage pos message)

-- | Blank lines and comment lines are skipped; the first line of content gives a break with
-- its indentation, which the layout requires to be zero.
scanFirstLine :: String -> Either LangError [Raw]
scanFirstLine source = do
  (indent, pos, rest) <- nextContentLine (Pos 1 1) source
  case rest of
    [] -> Right []
    _ -> (RawBreak indent pos :) <$> scan pos rest

-- | Skips blank and comment lines from the start of a line; returns the indentation of the next
-- line with content, where it starts, and the text from there.
nextContentLine :: Pos -> String -> Either LangError (Int, Pos, String)
nextContentLine (Pos line _) text =
  let (blanks, rest) = span (\c -> c == ' ' || c == '\t' || c == '\r') text
      pos = Pos line (length blanks + 1)
   in case rest of
        [] -> Right (0, pos, [])
        '\n' : more -> nextContentLine (Pos (line + 1) 1) more
        '#' : more -> nextContentLine (Pos line 1) (dropWhile (/= '\n') more)
        _
          | '\t' `elem` blanks -> lexError (Pos line 1) "tabs are not allowed in indentation: indent with spaces"
          | otherwise -> Right (length (filter (== ' ') blanks), pos, rest)

scan :: Pos -> String -> Either LangError [Raw]
scan pos@(Pos line column) text = case text of
  [] -> Right []
  '\n' : rest -> do
    (indent, next, more) <- nextContentLine (Pos (line + 1) 1) rest
    case more of
      [] -> Right []
      _ -> (RawBreak indent next :) <$> scan next more
  '#' : rest -> scan pos (dropWhile (/= '\n') rest)
  '\\' : '\n' : rest -> scan (Pos (line + 1) 1) rest
  '\\' : '\r' : '\n' : rest -> scan (Pos (line + 1) 1) rest
  c : rest
    | c == ' ' || c == '\t' || c == '\r' -> scan (Pos line (column + 1)) rest
    | isAlpha c || c == '_' ->
        let (word, after) = span (\x -> isAlphaNum x || x == '_') text
            token = if word `elem` keywords then TKeyword word else TName word
         in emit token (length word) after
    | isDigit c -> number pos text >>= \(token, width, after) -> emit token width after
    | c == '"' || c == '\'' -> stringLiteral pos c rest >>= \(token, width, after) -> emit token width after
    | isOperatorChar c ->
        let (op, after) = span isOperatorChar text
         in emit (operatorToken op) (length op) after
    | otherwise -> case lookup c punctuation of
        Just token -> emit token 1 rest
        Nothing -> lexError pos ("unexpected character " <> show c)
  where
    emit token width after = (RawToken (Located pos token) :) <$> scan (Pos line (column + width)) after

punctuation :: [(Char, Token)]
punctuation =
  [ ('(', TLParen),
    (')', TRParen),
    ('[', TLBracket),
    (']', TRBracket),
    (',', TComma),
    (':', TColon)
  ]

-- | The characters operators are made of. An operator is the longest run of them.
isOperatorChar :: Char -> Bool
isOperatorChar c = c `elem` ("+-*/%<>=!&|^~?@$." :: String)

operatorToken :: String -> Token
operatorToken op = case op of
  "=" -> TAssign
  _
    | '=' : reversedBase <- reverse op,
      base <- reverse reversedBase,
      base `elem` ["+", "-", "*", "/", "//", "%", "**"] ->
        TAugmented base
    | otherwise -> TOperator op

-- | An integer, or a float with a fraction or an exponent, converted exactly then rounded once.
number :: Pos -> String -> Either LangError (Token, Int, String)
number pos text =
  let (whole, afterWhole) = span isDigit text
      (fraction, afterFraction) = case afterWhole of
        '.' : d : rest | isDigit d -> let (digits, more) = span isDigit (d : rest) in (Just digits, more)
        _ -> (Nothing, afterWhole)
      (exponentPart, afterExponent) = case afterFraction of
        e : rest | e == 'e' || e == 'E' -> case rest of
          sign : d : more | sign `elem` ("+-" :: String), isDigit d -> signed sign (d : more)
          d : _ | isDigit d -> let (digits, more) = span isDigit rest in (Just (digitsValue digits, 1 + length digits), more)
          _ -> (Nothing, afterFraction)
        _ -> (Nothing, afterFraction)
      signed sign rest =
        let (digits, more) = span isDigit rest
            value = digitsValue digits
         in (Just (if sign == '-' then negate value else value, 2 + length digits), more)
      width = length whole + maybe 0 ((+ 1) . length) fraction + maybe 0 snd exponentPart
   in case (fraction, exponentPart) of
        (Nothing, Nothing) -> Right (TInt (digitsValue whole), width, afterExponent)
        _ ->
          let digits = whole <> concat fraction
              scale = maybe 0 fst exponentPart - toInteger (maybe 0 length fraction)
              magnitude = digitsValue digits
              value
                | scale >= 0 = fromRational (toRational (magnitude * 10 ^ scale))
                | otherwise = fromRational (magnitude % (10 ^ negate scale))
           in if abs scale > 100000
                then lexError pos "this number's exponent is too large"
                else Right (TFloat value, width, afterExponent)

digitsValue :: String -> Integer
digitsValue = List.foldl' (\acc d -> acc * 10 + toInteger (digitToInt d)) 0

-- | A string in single or double quotes, on one line, with the usual escapes.
stringLiteral :: Pos -> Char -> String -> Either LangError (Token, Int, String)
stringLiteral pos quote = go [] 1
  where
    go acc width text = case text of
      [] -> unclosed
      '\n' : _ -> unclosed
      c : rest
        | c == quote -> Right (TString (reverse acc), width + 1, rest)
        | c == '\\' -> case rest of
            e : more | Just decoded <- lookup e escapes -> go (decoded : acc) (width + 2) more
            e : _ | e /= '\n' -> lexError pos ("unknown escape \\" <> [e] <> " in this string")
            _ -> unclosed
        | otherwise -> go (c : acc) (width + 1) rest
    unclosed = lexError pos "this string is not closed on its line"
    escapes = [('n', '\n'), ('t', '\t'), ('r', '\r'), ('0', '\0'), ('\\', '\\'), ('\'', '\''), ('"', '"')]

-- | Turns line breaks into newlines, indents and dedents, except where a line continues.
layout :: [Raw] -> Either LangError [Located]
layout = go [0] [] Nothing Nothing
  where
    -- Indentation levels, open brackets (with where they opened), the first token of the
    -- logical line, the last token emitted.
    go :: [Int] -> [(Token, Pos)] -> Maybe Token -> Maybe Located -> [Raw] -> Either LangError [Located]
    go levels brackets first previous raws = case raws of
      [] -> finish levels brackets previous
      RawToken located@(Located pos token) : rest -> do
        brackets' <- matchBracket brackets pos token
        let first' = first <|> Just token
        (located :) <$> go levels brackets' first' (Just located) rest
      RawBreak indent pos : rest -> case previous of
        Nothing
          | indent > 0 -> lexError pos "unexpected indentation at the start of the program"
          | otherwise -> go levels brackets first previous rest
        Just lastToken
          | not (null brackets) || continues first (locToken lastToken) -> go levels brackets first previous rest
          | otherwise -> do
              (changes, levels') <- indentation pos indent levels
              let newline = Located (locPos lastToken) TNewline
              ((newline : changes) <>) <$> go levels' brackets Nothing (Just newline) rest
    finish levels brackets previous = case brackets of
      (open, pos) : _ -> lexError pos ("this " <> bracketName open <> " is never closed")
      [] ->
        let end = maybe (Pos 1 1) locPos previous
            newline = case previous of
              Just (Located _ TNewline) -> []
              Just _ -> [Located end TNewline]
              Nothing -> []
            dedents = [Located end TDedent | level <- levels, level > 0]
         in Right (newline <> dedents <> [Located end TEnd])

-- | The tokens a change of indentation gives, and the new levels.
indentation :: Pos -> Int -> [Int] -> Either LangError ([Located], [Int])
indentation pos indent levels = case levels of
  current : outer
    | indent == current -> Right ([], levels)
    | indent > current -> Right ([Located pos TIndent], indent : levels)
    | otherwise -> do
        (dedents, remaining) <- indentation pos indent outer
        if indent `elem` levels
          then Right (Located pos TDedent : dedents, remaining)
          else lexError pos "this line's indentation matches no enclosing block"
  [] -> lexError pos "this line's indentation matches no enclosing block"

matchBracket :: [(Token, Pos)] -> Pos -> Token -> Either LangError [(Token, Pos)]
matchBracket brackets pos token = case token of
  TLParen -> Right ((TLParen, pos) : brackets)
  TLBracket -> Right ((TLBracket, pos) : brackets)
  TRParen -> close TLParen ")"
  TRBracket -> close TLBracket "]"
  _ -> Right brackets
  where
    close opening closing = case brackets of
      (open, _) : rest | open == opening -> Right rest
      (open, openPos) : _ ->
        lexError pos (closing <> " does not close the " <> bracketName open <> " opened at line " <> show (posLine openPos) <> ", column " <> show (posColumn openPos))
      [] -> lexError pos ("unexpected " <> closing <> ": nothing is open")

isFixityDeclaration :: Maybe Token -> Bool
isFixityDeclaration first = case first of
  Just (TKeyword word) -> word `elem` ["infixl", "infixr", "infix"]
  _ -> False

bracketName :: Token -> String
bracketName token = case token of
  TLParen -> "("
  _ -> "["

-- | A line ending with one of these goes on: no statement can end with it, except a fixity
-- declaration, which ends with an operator.
continues :: Maybe Token -> Token -> Bool
continues first token = case token of
  TOperator _ -> not (isFixityDeclaration first)
  TAssign -> True
  TAugmented _ -> True
  TComma -> True
  TKeyword word -> word `notElem` ["return", "pass", "break", "continue", "True", "False", "None"]
  _ -> False
