-- | The S-expressions of part 1, as the reader returns them: syntax, before any evaluation.
module Glados.Lisp.Datum
  ( Datum (..),
    list,
    dotted,
    datumElements,
  )
where

-- | A datum: an atom or a list. A list is proper when its tail is 'Nothing'; @(a b . c)@ is
-- @DList [a, b] (Just c)@. 'dotted' keeps the invariant that a dotted tail is never a list.
data Datum
  = DInt !Integer
  | DBool !Bool
  | DSymbol !String
  | DString !String
  | DList ![Datum] !(Maybe Datum)
  deriving (Eq, Show)

-- | A proper list.
list :: [Datum] -> Datum
list items = DList items Nothing

-- | @(items . tail)@, normalised as the reader does: @(a . (b c))@ is @(a b c)@.
dotted :: [Datum] -> Datum -> Datum
dotted items (DList rest tailEnd) = DList (items <> rest) tailEnd
dotted [] tailEnd = tailEnd
dotted items tailEnd = DList items (Just tailEnd)

-- | The elements of a proper list, or 'Nothing' for any other datum.
datumElements :: Datum -> Maybe [Datum]
datumElements (DList items Nothing) = Just items
datumElements _ = Nothing
