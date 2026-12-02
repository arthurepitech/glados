-- | The syntax tree of part 2.
--
-- Sugar leaves no trace here: @elif@ is an @if@ inside the @else@, @x += e@ is @x = x + e@,
-- and @a \<+\> b@, an operator the program defines, is the call @(\<+\>)(a, b)@. Every node that
-- can fail at run time keeps the position of what to point at.
module Glados.Lang.Syntax
  ( Name,
    Program,
    Stmt (..),
    Expr (..),
    Literal (..),
    UnOp (..),
    BinOp (..),
    Assoc (..),
    binOpSymbol,
    binOps,
    exprPos,
    forgetPositions,
  )
where

import Glados.Lang.Position (Pos, noPos)

type Name = String

type Program = [Stmt]

data Stmt
  = SExpr !Expr
  | SAssign !Pos !Name !Expr
  | -- | @xs[i] = e@: lists are values, so this stores a new list in @xs@.
    SAssignIndex !Pos !Name !Expr !Expr
  | SIf !Pos !Expr ![Stmt] ![Stmt]
  | SWhile !Pos !Expr ![Stmt]
  | SFor !Pos !Name !Expr ![Stmt]
  | -- | A function, or a binary operator when the name is symbolic.
    SDef !Pos !Name ![Name] ![Stmt]
  | SReturn !Pos !(Maybe Expr)
  | SPass
  | SBreak !Pos
  | SContinue !Pos
  | -- | @infixl 6 \<+\>@: how the operators group, for the whole program.
    SFixity !Pos !Assoc !Int ![Name]
  deriving (Eq, Show)

data Expr
  = ELit !Pos !Literal
  | EVar !Pos !Name
  | EList !Pos ![Expr]
  | ECall !Pos !Expr ![Expr]
  | EIndex !Pos !Expr !Expr
  | ESlice !Pos !Expr !(Maybe Expr) !(Maybe Expr)
  | EUnary !Pos !UnOp !Expr
  | EBinary !Pos !BinOp !Expr !Expr
  | EAnd !Pos !Expr !Expr
  | EOr !Pos !Expr !Expr
  | -- | @a if condition else b@: the condition, then @a@, then @b@.
    ECond !Pos !Expr !Expr !Expr
  | ELambda !Pos ![Name] !Expr
  deriving (Eq, Show)

data Literal
  = LInt !Integer
  | LFloat !Double
  | LStr !String
  | LBool !Bool
  | LNone
  deriving (Eq, Show)

data UnOp = Neg | Not
  deriving (Eq, Show, Enum, Bounded)

data BinOp = Add | Sub | Mul | Div | FloorDiv | Mod | Pow | Eq | Ne | Lt | Le | Gt | Ge
  deriving (Eq, Show, Enum, Bounded)

data Assoc = AssocLeft | AssocRight | AssocNone
  deriving (Eq, Show)

binOps :: [BinOp]
binOps = [minBound .. maxBound]

binOpSymbol :: BinOp -> String
binOpSymbol op = case op of
  Add -> "+"
  Sub -> "-"
  Mul -> "*"
  Div -> "/"
  FloorDiv -> "//"
  Mod -> "%"
  Pow -> "**"
  Eq -> "=="
  Ne -> "!="
  Lt -> "<"
  Le -> "<="
  Gt -> ">"
  Ge -> ">="

exprPos :: Expr -> Pos
exprPos e = case e of
  ELit p _ -> p
  EVar p _ -> p
  EList p _ -> p
  ECall p _ _ -> p
  EIndex p _ _ -> p
  ESlice p _ _ _ -> p
  EUnary p _ _ -> p
  EBinary p _ _ _ -> p
  EAnd p _ _ -> p
  EOr p _ _ -> p
  ECond p _ _ _ -> p
  ELambda p _ _ -> p

-- | The same program with every position cleared: two programs that say the same thing are
-- then equal, however they were written.
forgetPositions :: Program -> Program
forgetPositions = map stmt
  where
    stmt s = case s of
      SExpr e -> SExpr (expr e)
      SAssign _ n e -> SAssign noPos n (expr e)
      SAssignIndex _ n i e -> SAssignIndex noPos n (expr i) (expr e)
      SIf _ c t e -> SIf noPos (expr c) (map stmt t) (map stmt e)
      SWhile _ c b -> SWhile noPos (expr c) (map stmt b)
      SFor _ n e b -> SFor noPos n (expr e) (map stmt b)
      SDef _ n ps b -> SDef noPos n ps (map stmt b)
      SReturn _ e -> SReturn noPos (expr <$> e)
      SPass -> SPass
      SBreak _ -> SBreak noPos
      SContinue _ -> SContinue noPos
      SFixity _ a p ops -> SFixity noPos a p ops
    expr e = case e of
      ELit _ l -> ELit noPos l
      EVar _ n -> EVar noPos n
      EList _ xs -> EList noPos (map expr xs)
      ECall _ f xs -> ECall noPos (expr f) (map expr xs)
      EIndex _ a i -> EIndex noPos (expr a) (expr i)
      ESlice _ a l u -> ESlice noPos (expr a) (expr <$> l) (expr <$> u)
      EUnary _ op a -> EUnary noPos op (expr a)
      EBinary _ op a b -> EBinary noPos op (expr a) (expr b)
      EAnd _ a b -> EAnd noPos (expr a) (expr b)
      EOr _ a b -> EOr noPos (expr a) (expr b)
      ECond _ c a b -> ECond noPos (expr c) (expr a) (expr b)
      ELambda _ ps b -> ELambda noPos ps (expr b)
