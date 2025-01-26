-- | What a run of a program does, as a lazy stream: text on the standard output or the error
-- output, in order, then the exit status. The language code stays pure; only the command line
-- performs the writes, as they come, so a program that never ends still shows its output.
module Glados.Common.Output
  ( Output (..),
    errorExit,
    failureStatus,
    collectOutput,
  )
where

import System.Exit (ExitCode (..))

data Output
  = Out !String Output
  | Err !String Output
  | Done !ExitCode

-- | The subject's status for every error.
failureStatus :: ExitCode
failureStatus = ExitFailure 84

-- | A message on the error output, then exit status 84.
errorExit :: String -> Output
errorExit message = Err (message <> "\n") (Done failureStatus)

-- | The whole standard output, error output and status of a run that ends.
collectOutput :: Output -> (String, String, ExitCode)
collectOutput output = case output of
  Out text rest -> let (out, err, code) = collectOutput rest in (text <> out, err, code)
  Err text rest -> let (out, err, code) = collectOutput rest in (out, text <> err, code)
  Done code -> ("", "", code)
