-- | The bytecode as text: one function after another, one instruction per line, with the
-- constant, name or slot each one refers to.
module Glados.Bytecode.Listing
  ( listing,
    instructionText,
    instructionNote,
  )
where

import Data.Char (toUpper)
import Data.List qualified as List
import Data.Maybe (fromMaybe)
import Glados.Bytecode.Instruction
import Glados.Lang.Pretty (floatLiteral, quoteString)
import Glados.Lang.Syntax (binOpSymbol)

listing :: Program -> String
listing program = List.intercalate "\n" (zipWith function [0 :: Int ..] (programFunctions program))
  where
    function index f =
      unlines $
        [ "function " <> show index <> " " <> functionName f <> " (" <> plural (functionParams f) "parameter" <> ")",
          "  locals: " <> names (functionLocals f),
          "  captures: " <> names (functionCaptures f)
        ]
          <> zipWith (line f) [0 :: Int ..] (functionCode f)
    line f ip instr =
      let text = instructionText instr
          note = instructionNote program f instr
       in "  " <> pad 5 (show ip) <> (if null note then text else pad 26 text <> "; " <> note)
    names xs = if null xs then "none" else List.intercalate ", " xs
    pad n s = s <> replicate (max 1 (n - length s)) ' '
    plural n word = show n <> " " <> word <> (if n == 1 then "" else "s")

-- | The instruction and its operands, as the listing names them.
instructionText :: Instr -> String
instructionText instr = case instr of
  PushConst i -> "PUSH_CONST " <> show i
  PushNone -> "PUSH_NONE"
  PushBool b -> "PUSH_BOOL " <> (if b then "True" else "False")
  LoadLocal i -> "LOAD_LOCAL " <> show i
  StoreLocal i -> "STORE_LOCAL " <> show i
  LoadCapture i -> "LOAD_CAPTURE " <> show i
  LoadSelf -> "LOAD_SELF"
  LoadGlobal i -> "LOAD_GLOBAL " <> show i
  StoreGlobal i -> "STORE_GLOBAL " <> show i
  MakeClosure f sources -> "MAKE_CLOSURE " <> show f <> concatMap ((" " <>) . source) sources
  MakeList n -> "MAKE_LIST " <> show n
  Call n -> "CALL " <> show n
  TailCall n -> "TAIL_CALL " <> show n
  Return -> "RETURN"
  Jump a -> "JUMP " <> show a
  JumpIfFalse _ a -> "JUMP_IF_FALSE " <> show a
  JumpIfTrue _ a -> "JUMP_IF_TRUE " <> show a
  CheckBool _ -> "CHECK_BOOL"
  Unary op -> "UNARY " <> map toUpper (show op)
  Binary op -> "BINARY " <> binOpSymbol op
  Index -> "INDEX"
  Slice lower upper -> "SLICE" <> (if lower then " lower" else "") <> (if upper then " upper" else "")
  SetIndex -> "SET_INDEX"
  Elements -> "ELEMENTS"
  ForNext l c a -> "FOR_NEXT " <> show l <> " " <> show c <> " " <> show a
  Pop -> "POP"
  where
    source s = case s of
      FromLocal i -> "local:" <> show i
      FromCapture i -> "capture:" <> show i
      FromSelf -> "self"

-- | What an operand stands for: the constant, the name, the function.
instructionNote :: Program -> Function -> Instr -> String
instructionNote program f instr = case instr of
  PushConst i -> maybe "" constantText (at (programConstants program) i)
  LoadLocal i -> local i
  StoreLocal i -> local i
  LoadCapture i -> fromMaybe "" (at (functionCaptures f) i)
  LoadSelf -> functionName f
  LoadGlobal i -> global i
  StoreGlobal i -> global i
  MakeClosure i _ -> maybe "" functionName (at (programFunctions program) i)
  JumpIfFalse c _ -> constructName c
  JumpIfTrue c _ -> constructName c
  CheckBool c -> constructName c
  ForNext l _ _ -> local l
  _ -> ""
  where
    local i = fromMaybe "" (at (functionLocals f) i)
    global i = fromMaybe "" (at (programNames program) i)
    at xs i = case drop i xs of
      x : _ | i >= 0 -> Just x
      _ -> Nothing
    constantText c = case c of
      CInt n -> show n
      CFloat d -> floatLiteral d
      CStr s -> quoteString s
