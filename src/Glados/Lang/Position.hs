-- | Where something is in the source text, and the errors that point there.
module Glados.Lang.Position
  ( Pos (..),
    startPos,
    noPos,
    Stage (..),
    LangError (..),
    renderLangError,
  )
where

-- | Line and column, both from 1.
data Pos = Pos {posLine :: !Int, posColumn :: !Int}
  deriving (Eq, Ord, Show)

startPos :: Pos
startPos = Pos 1 1

-- | The position of a node built by a test or a generator, not read from text.
noPos :: Pos
noPos = Pos 0 0

-- | Which step found the error: reading the text, checking the program, or running it.
data Stage = SyntaxStage | CompileStage | RuntimeStage
  deriving (Eq, Show)

data LangError = LangError
  { errorStage :: !Stage,
    errorPos :: !Pos,
    errorMessage :: !String
  }
  deriving (Eq, Show)

-- | @prog.gld:3:7: runtime error: division by zero@, as compilers report errors.
renderLangError :: String -> LangError -> String
renderLangError source (LangError stage (Pos line column) message) =
  source <> ":" <> show line <> ":" <> show column <> ": " <> stageName <> ": " <> message
  where
    stageName = case stage of
      SyntaxStage -> "syntax error"
      CompileStage -> "error"
      RuntimeStage -> "runtime error"
