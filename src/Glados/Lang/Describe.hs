-- | Part 2 shown as data: the tokens, the syntax tree and the bytecode as JSON, and the tree as
-- indented text, for @--tokens@, @--ast@ and the page.
module Glados.Lang.Describe
  ( tokenJson,
    tokenText,
    treeJson,
    treeText,
    bytecodeJson,
  )
where

import Data.List qualified as List
import Glados.Bytecode.Instruction
import Glados.Bytecode.Listing (instructionNote, instructionText)
import Glados.Common.Json (Json (..))
import Glados.Lang.Position (Pos (..))
import Glados.Lang.Pretty (floatLiteral, quoteString)
import Glados.Lang.Syntax hiding (Program)
import Glados.Lang.Token (Located (..), Token (..))

-- | A token's kind and its text.
tokenParts :: Token -> (String, String)
tokenParts token = case token of
  TName n -> ("name", n)
  TKeyword k -> ("keyword", k)
  TInt n -> ("int", show n)
  TFloat d -> ("float", floatLiteral d)
  TString s -> ("string", quoteString s)
  TOperator op -> ("operator", op)
  TAssign -> ("assign", "=")
  TAugmented op -> ("assign", op <> "=")
  TLParen -> ("bracket", "(")
  TRParen -> ("bracket", ")")
  TLBracket -> ("bracket", "[")
  TRBracket -> ("bracket", "]")
  TComma -> ("comma", ",")
  TColon -> ("colon", ":")
  TNewline -> ("newline", "NEWLINE")
  TIndent -> ("indent", "INDENT")
  TDedent -> ("dedent", "DEDENT")
  TEnd -> ("end", "END")

tokenJson :: Located -> Json
tokenJson (Located (Pos line column) token) =
  let (kind, text) = tokenParts token
   in JObject [("line", JInt (toInteger line)), ("column", JInt (toInteger column)), ("kind", JString kind), ("text", JString text)]

tokenText :: Located -> String
tokenText (Located (Pos line column) token) =
  let (kind, text) = tokenParts token
      place = show line <> ":" <> show column
   in place <> replicate (max 1 (8 - length place)) ' ' <> kind <> replicate (max 1 (10 - length kind)) ' ' <> text

-- | A node of the tree: what it is, where, and its children.
data Node = Node String Pos [Node]

statementNode :: Stmt -> Node
statementNode s = case s of
  SExpr e -> expressionNode e
  SAssign pos name e -> Node ("assign " <> name) pos [expressionNode e]
  SAssignIndex pos name i e -> Node ("assign an element of " <> name) pos [expressionNode i, expressionNode e]
  SIf pos c t e -> Node "if" pos ([expressionNode c, block "then" pos t] <> [block "else" pos e | not (null e)])
  SWhile pos c b -> Node "while" pos [expressionNode c, block "do" pos b]
  SFor pos name e b -> Node ("for " <> name) pos [expressionNode e, block "do" pos b]
  SDef pos name params b -> Node ("def " <> name <> "(" <> List.intercalate ", " params <> ")") pos (map statementNode b)
  SReturn pos e -> Node "return" pos (map expressionNode (maybe [] pure e))
  SPass -> Node "pass" (Pos 0 0) []
  SBreak pos -> Node "break" pos []
  SContinue pos -> Node "continue" pos []
  SFixity pos assoc precedence ops -> Node (fixityName assoc <> " " <> show precedence <> " " <> unwords ops) pos []
  where
    block label pos body = Node label pos (map statementNode body)
    fixityName a = case a of
      AssocLeft -> "infixl"
      AssocRight -> "infixr"
      AssocNone -> "infix"

expressionNode :: Expr -> Node
expressionNode e = case e of
  ELit pos literal -> Node (literalText literal) pos []
  EVar pos name -> Node ("name " <> name) pos []
  EList pos items -> Node "list" pos (map expressionNode items)
  ECall pos f args -> Node "call" pos (expressionNode f : map expressionNode args)
  EIndex pos a i -> Node "index" pos [expressionNode a, expressionNode i]
  ESlice pos a l u -> Node "slice" pos (expressionNode a : map bound [("from", l), ("to", u)])
  EUnary pos op a -> Node (if op == Neg then "negate" else "not") pos [expressionNode a]
  EBinary pos op a b -> Node ("binary " <> binOpSymbol op) pos [expressionNode a, expressionNode b]
  EAnd pos a b -> Node "and" pos [expressionNode a, expressionNode b]
  EOr pos a b -> Node "or" pos [expressionNode a, expressionNode b]
  ECond pos c a b -> Node "conditional" pos [expressionNode c, expressionNode a, expressionNode b]
  ELambda pos params body -> Node ("lambda (" <> List.intercalate ", " params <> ")") pos [expressionNode body]
  where
    bound (label, b) = case b of
      Just x -> Node label (exprPos x) [expressionNode x]
      Nothing -> Node (label <> " the end") (exprPos e) []
    literalText literal = case literal of
      LInt n -> "int " <> show n
      LFloat d -> "float " <> floatLiteral d
      LStr s -> "str " <> quoteString s
      LBool b -> if b then "True" else "False"
      LNone -> "None"

nodeJson :: Node -> Json
nodeJson (Node label (Pos line column) children) =
  JObject [("label", JString label), ("line", JInt (toInteger line)), ("column", JInt (toInteger column)), ("children", JArray (map nodeJson children))]

treeJson :: [Stmt] -> Json
treeJson program = nodeJson (Node "program" (Pos 1 1) (map statementNode program))

treeText :: [Stmt] -> String
treeText program = unlines (concatMap (render 0 . statementNode) program)
  where
    render depth (Node label (Pos line column) children) =
      (replicate (2 * depth) ' ' <> label <> "  @" <> show line <> ":" <> show column) : concatMap (render (depth + 1)) children

bytecodeJson :: Program -> Json
bytecodeJson program =
  JObject
    [ ("constants", JInt (toInteger (length (programConstants program)))),
      ("names", JArray (map JString (programNames program))),
      ("functions", JArray (zipWith function [0 :: Integer ..] (programFunctions program)))
    ]
  where
    function index f =
      JObject
        [ ("index", JInt index),
          ("name", JString (functionName f)),
          ("params", JInt (toInteger (functionParams f))),
          ("locals", JArray (map JString (functionLocals f))),
          ("captures", JArray (map JString (functionCaptures f))),
          ("code", JArray (zipWith (instruction f) (functionCode f) (functionPositions f)))
        ]
    instruction f instr (Pos line column) =
      JObject
        [ ("op", JString (instructionText instr)),
          ("note", JString (instructionNote program f instr)),
          ("line", JInt (toInteger line)),
          ("column", JInt (toInteger column))
        ]
