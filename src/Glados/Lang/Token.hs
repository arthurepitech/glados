-- | The tokens of part 2, as the lexer gives them to the parser.
module Glados.Lang.Token
  ( Token (..),
    Located (..),
    describeToken,
    keywords,
  )
where

import Glados.Lang.Position (Pos)

data Token
  = TName !String
  | TKeyword !String
  | TInt !Integer
  | TFloat !Double
  | TString !String
  | -- | Any operator: the built-in ones and those the program defines.
    TOperator !String
  | TAssign
  | -- | @+=@ and the like: the operator before the @=@.
    TAugmented !String
  | TLParen
  | TRParen
  | TLBracket
  | TRBracket
  | TComma
  | TColon
  | -- | The end of a logical line.
    TNewline
  | -- | One more level of indentation.
    TIndent
  | -- | One level of indentation less.
    TDedent
  | TEnd
  deriving (Eq, Show)

data Located = Located {locPos :: !Pos, locToken :: !Token}
  deriving (Eq, Show)

keywords :: [String]
keywords =
  [ "and",
    "break",
    "continue",
    "def",
    "elif",
    "else",
    "False",
    "for",
    "if",
    "in",
    "infix",
    "infixl",
    "infixr",
    "lambda",
    "None",
    "not",
    "or",
    "pass",
    "return",
    "True",
    "while"
  ]

-- | How an error message names a token.
describeToken :: Token -> String
describeToken token = case token of
  TName name -> "the name " <> name
  TKeyword word -> "the keyword " <> word
  TInt n -> "the number " <> show n
  TFloat _ -> "a number"
  TString _ -> "a string"
  TOperator op -> "the operator " <> op
  TAssign -> "="
  TAugmented op -> op <> "="
  TLParen -> "("
  TRParen -> ")"
  TLBracket -> "["
  TRBracket -> "]"
  TComma -> ","
  TColon -> ":"
  TNewline -> "the end of the line"
  TIndent -> "an indented block"
  TDedent -> "the end of the block"
  TEnd -> "the end of the program"
