-- | The bytecode: a program is a list of functions, each a list of instructions for a stack
-- machine, with the constants and global names they refer to by number.
module Glados.Bytecode.Instruction
  ( Program (..),
    Function (..),
    Constant (..),
    Instr (..),
    Capture (..),
    Construct (..),
    constructName,
    mainFunction,
  )
where

import Glados.Lang.Position (Pos)
import Glados.Lang.Syntax (BinOp, UnOp)

data Program = Program
  { -- | The name of the source file, for error messages.
    programSource :: !String,
    programConstants :: ![Constant],
    programNames :: ![String],
    -- | The first function is the top level of the program.
    programFunctions :: ![Function]
  }
  deriving (Eq, Show)

data Function = Function
  { functionName :: !String,
    functionParams :: !Int,
    -- | The names of the local slots: parameters first, then other locals, then the hidden
    -- counters of @for@ loops.
    functionLocals :: ![String],
    -- | The names of the values a closure of this function captures, in order.
    functionCaptures :: ![String],
    functionCode :: ![Instr],
    -- | For each instruction, the place of the source it comes from.
    functionPositions :: ![Pos]
  }
  deriving (Eq, Show)

data Constant
  = CInt !Integer
  | CFloat !Double
  | CStr !String
  deriving (Eq, Show)

-- | Where a new closure takes each value it captures, in the function that creates it.
data Capture = FromLocal !Int | FromCapture !Int | FromSelf
  deriving (Eq, Show)

-- | What a conditional jump belongs to, for the error when its condition is not a bool.
data Construct = ForIf | ForWhile | ForAnd | ForOr
  deriving (Eq, Show, Enum, Bounded)

constructName :: Construct -> String
constructName c = case c of
  ForIf -> "if"
  ForWhile -> "while"
  ForAnd -> "and"
  ForOr -> "or"

data Instr
  = PushConst !Int
  | PushNone
  | PushBool !Bool
  | LoadLocal !Int
  | StoreLocal !Int
  | LoadCapture !Int
  | -- | The function running, as a value: a nested @def@ calling itself.
    LoadSelf
  | LoadGlobal !Int
  | StoreGlobal !Int
  | MakeClosure !Int ![Capture]
  | MakeList !Int
  | -- | Pops the arguments, then the function; pushes the result.
    Call !Int
  | -- | A call whose result the caller returns: the callee replaces the caller's frame.
    TailCall !Int
  | Return
  | Jump !Int
  | -- | Pops a bool and jumps when it is false; anything else is an error.
    JumpIfFalse !Construct !Int
  | JumpIfTrue !Construct !Int
  | -- | Checks that the top of the stack is a bool, without popping it.
    CheckBool !Construct
  | Unary !UnOp
  | Binary !BinOp
  | Index
  | -- | With a lower bound, an upper bound: each present bound is on the stack.
    Slice !Bool !Bool
  | -- | Pops a value, an index and a list; pushes the list with that element replaced.
    SetIndex
  | -- | Turns the value a @for@ loop goes through into the list of its elements.
    Elements
  | -- | @ForNext list counter exit@: pushes the next element of the list in the local slot
    -- @list@, counting in slot @counter@, or jumps to @exit@ when there is none left.
    ForNext !Int !Int !Int
  | Pop
  deriving (Eq, Show)

mainFunction :: Int
mainFunction = 0
