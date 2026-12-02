-- | How infix operators group: built-in priorities, and those a program declares with
-- @infixl@, @infixr@ and @infix@ (precedence 0 to 9, as in Haskell).
module Glados.Lang.Fixity
  ( Fixity (..),
    FixityTable,
    builtinFixity,
    lookupFixity,
    defaultFixity,
    builtinOperators,
    negationPrecedence,
    notPrecedence,
    isBuiltinOperator,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Glados.Lang.Syntax (Assoc (..), BinOp (..), binOpSymbol, binOps)

data Fixity = Fixity {fixityAssoc :: !Assoc, fixityPrecedence :: !Int}
  deriving (Eq, Show)

-- | The fixities a program declares.
type FixityTable = Map String Fixity

-- | Python's priorities on Haskell's scale: @or@, @and@, comparisons (which do not chain),
-- @+ -@, @* / // %@, then @**@, which groups to the right.
builtinFixity :: String -> Maybe Fixity
builtinFixity op = case op of
  "or" -> Just (Fixity AssocRight 2)
  "and" -> Just (Fixity AssocRight 3)
  _ -> lookup op [(binOpSymbol b, fixityOf b) | b <- binOps]
  where
    fixityOf b = case b of
      Add -> Fixity AssocLeft 6
      Sub -> Fixity AssocLeft 6
      Mul -> Fixity AssocLeft 7
      Div -> Fixity AssocLeft 7
      FloorDiv -> Fixity AssocLeft 7
      Mod -> Fixity AssocLeft 7
      Pow -> Fixity AssocRight 8
      _ -> Fixity AssocNone 4

-- | A defined operator without a declaration groups to the left, tightest (Haskell's rule).
defaultFixity :: Fixity
defaultFixity = Fixity AssocLeft 9

lookupFixity :: FixityTable -> String -> Fixity
lookupFixity table op = case builtinFixity op of
  Just fixity -> fixity
  Nothing -> Map.findWithDefault defaultFixity op table

builtinOperators :: [String]
builtinOperators = map binOpSymbol binOps

isBuiltinOperator :: String -> Bool
isBuiltinOperator op = op `elem` builtinOperators

-- | Unary minus binds tighter than @*@ and looser than @**@: @-2 ** 2@ is @-(2 ** 2)@, as in
-- Python; @not@ applies to a whole comparison: @not a == b@ is @not (a == b)@.
negationPrecedence, notPrecedence :: Int
negationPrecedence = 8
notPrecedence = 4
