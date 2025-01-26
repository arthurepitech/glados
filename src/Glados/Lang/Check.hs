-- | What both the interpreter and the compiler need to know of a program before running it:
-- the local variables of each function, and the statements that are misplaced.
module Glados.Lang.Check
  ( checkProgram,
    localNames,
  )
where

import Data.List qualified as List
import Glados.Lang.Position (LangError (..), Stage (..))
import Glados.Lang.Syntax

-- | @return@ outside a function, @break@ and @continue@ outside a loop. Expressions hold no
-- statements, so only statements are walked.
checkProgram :: Program -> Either LangError ()
checkProgram = mapM_ (stmt False False)
  where
    stmt inFunction inLoop s = case s of
      SReturn pos _ | not inFunction -> Left (LangError CompileStage pos "return outside a function")
      SBreak pos | not inLoop -> Left (LangError CompileStage pos "break outside a loop")
      SContinue pos | not inLoop -> Left (LangError CompileStage pos "continue outside a loop")
      SIf _ _ consequent alternative -> mapM_ (stmt inFunction inLoop) (consequent <> alternative)
      SWhile _ _ body -> mapM_ (stmt inFunction True) body
      SFor _ _ _ body -> mapM_ (stmt inFunction True) body
      SDef _ _ _ body -> mapM_ (stmt True False) body
      _ -> Right ()

-- | The local variables of a function: its parameters, then every name its body assigns
-- (outside nested functions), in order of first appearance. A name assigned anywhere in the
-- body is local everywhere in it, as in Python.
localNames :: [Name] -> [Stmt] -> [Name]
localNames params body = List.nub (params <> concatMap assigned body)
  where
    assigned s = case s of
      SAssign _ name _ -> [name]
      SAssignIndex _ name _ _ -> [name]
      SIf _ _ t e -> concatMap assigned (t <> e)
      SWhile _ _ b -> concatMap assigned b
      SFor _ name _ b -> name : concatMap assigned b
      SDef _ name _ _ -> [name]
      _ -> []
