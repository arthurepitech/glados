-- | Part 1 from end to end: each form of the program is read, expanded, evaluated and its value
-- written, like Chez Scheme's REPL, until the end of the text or the first error, which stops
-- the program with exit status 84 as the subject requires.
module Glados.Lisp.Run
  ( runLisp,
  )
where

import Glados.Common.Output (Output (..), errorExit)
import Glados.Lisp.Core (Value (..))
import Glados.Lisp.Error (LispError (..), renderError)
import Glados.Lisp.Eval (Machine (..), Run (..), evaluate, initialMachine)
import Glados.Lisp.Expand (expandTopLevel)
import Glados.Lisp.Printer (write)
import Glados.Lisp.Reader (describeReadError, readDatum)
import System.Exit (ExitCode (..))

-- | Runs a whole program.
runLisp :: String -> Output
runLisp = forms initialMachine

forms :: Machine -> String -> Output
forms machine text = case readDatum text of
  Left err -> failed (LispError (Just "read") (describeReadError err))
  Right Nothing -> Done ExitSuccess
  Right (Just (datum, rest)) -> case expandTopLevel (machineGlobals machine) datum (machineNext machine) of
    Left err -> failed err
    Right (core, next) -> follow (evaluate machine {machineNext = next} core) rest

follow :: Run -> String -> Output
follow running rest = case running of
  Emit text more -> Out text (follow more rest)
  Finished (Left err) -> failed err
  Finished (Right (Void, machine)) -> forms machine rest
  Finished (Right (value, machine)) -> Out (write value <> "\n") (forms machine rest)

failed :: LispError -> Output
failed = errorExit . renderError
