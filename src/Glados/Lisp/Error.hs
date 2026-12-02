-- | The errors of part 1, worded like Chez Scheme's conditions.
module Glados.Lisp.Error
  ( LispError (..),
    renderError,
    syntaxError,
  )
where

-- | Chez reports @Exception in car: 1 is not a pair@: 'errorWho' is @car@. Errors that are
-- nobody's, such as an unbound variable, have no who.
data LispError = LispError
  { errorWho :: !(Maybe String),
    errorMessage :: !String
  }
  deriving (Eq, Show)

-- | The subject's format: @*** ERROR : variable foo is not bound.@, and
-- @*** ERROR in car : 1 is not a pair.@ when Chez names who raised the error.
renderError :: LispError -> String
renderError (LispError who message) = "*** ERROR" <> maybe "" (" in " <>) who <> " : " <> message <> "."

-- | An error of the expander, which Chez reports without a who.
syntaxError :: String -> LispError
syntaxError = LispError Nothing
