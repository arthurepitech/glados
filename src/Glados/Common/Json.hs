-- | JSON output, written by hand: the page reads the tokens, the tree, the bytecode and the
-- trace of a program from it.
module Glados.Common.Json
  ( Json (..),
    renderJson,
  )
where

import Data.Char (intToDigit, ord)
import Data.List qualified as List

data Json
  = JNull
  | JBool !Bool
  | JInt !Integer
  | JString !String
  | JArray ![Json]
  | JObject ![(String, Json)]
  deriving (Eq, Show)

-- | Compact JSON (RFC 8259); the text is meant to be written as UTF-8.
renderJson :: Json -> String
renderJson value = go value ""
  where
    go v = case v of
      JNull -> showString "null"
      JBool True -> showString "true"
      JBool False -> showString "false"
      JInt n -> shows n
      JString s -> string s
      JArray items -> showChar '[' . commas (map go items) . showChar ']'
      JObject fields -> showChar '{' . commas [string k . showChar ':' . go x | (k, x) <- fields] . showChar '}'
    commas parts = foldr (.) id (List.intersperse (showChar ',') parts)
    string s = showChar '"' . foldr ((.) . escape) id s . showChar '"'
    escape c = case c of
      '"' -> showString "\\\""
      '\\' -> showString "\\\\"
      '\n' -> showString "\\n"
      '\r' -> showString "\\r"
      '\t' -> showString "\\t"
      _
        | ord c < 0x20 -> showString "\\u00" . showChar (intToDigit (ord c `div` 16)) . showChar (intToDigit (ord c `mod` 16))
        | otherwise -> showChar c
