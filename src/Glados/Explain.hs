-- | Everything the page shows of a part 2 program, as one JSON document: its tokens, its
-- syntax tree, its bytecode and the states of the virtual machine as it runs, step by step.
module Glados.Explain
  ( explain,
    traceLimit,
  )
where

import Data.Maybe (fromMaybe)
import Glados.Bytecode.Compiler (compileProgram)
import Glados.Bytecode.Listing (instructionText)
import Glados.Common.Json (Json (..))
import Glados.Lang.Describe (bytecodeJson, tokenJson, treeJson)
import Glados.Lang.Lexer (tokenize)
import Glados.Lang.Parser (parseTokens)
import Glados.Lang.Position (LangError (..), Pos (..), Stage (..), renderLangError)
import Glados.Lang.Value (Input)
import Glados.Vm.Machine (FrameView (..), Snapshot (..), trace)

-- | The most steps the trace records.
traceLimit :: Int
traceLimit = 2000

explain :: String -> String -> Input -> Json
explain source text input = JObject $ case tokenize text of
  Left err -> stages [] Nothing Nothing Nothing (Just err)
  Right tokens -> case parseTokens tokens of
    Left err -> stages (map tokenJson tokens) Nothing Nothing Nothing (Just err)
    Right program -> case compileProgram source program of
      Left err -> stages (map tokenJson tokens) (Just (treeJson program)) Nothing Nothing (Just err)
      Right bytecode -> stages (map tokenJson tokens) (Just (treeJson program)) (Just (bytecodeJson bytecode)) (Just (traceJson (trace (traceLimit + 1) bytecode input))) Nothing
  where
    stages tokens tree bytecode steps err =
      [ ("tokens", JArray tokens),
        ("tree", fromMaybe JNull tree),
        ("bytecode", fromMaybe JNull bytecode),
        ("trace", fromMaybe JNull steps),
        ("error", maybe JNull errorJson err)
      ]
    errorJson err@(LangError stage (Pos line column) message) =
      JObject
        [ ("stage", JString (stageName stage)),
          ("line", JInt (toInteger line)),
          ("column", JInt (toInteger column)),
          ("message", JString message),
          ("text", JString (renderLangError source err))
        ]
    stageName stage = case stage of
      SyntaxStage -> "syntax"
      CompileStage -> "compile"
      RuntimeStage -> "runtime"

-- | The steps, each with what was printed since the one before, and whether the run ended
-- within the limit.
traceJson :: [Snapshot] -> Json
traceJson snapshots =
  JObject
    [ ("steps", JArray (zipWith step (0 : map (length . snapshotOutput) kept) kept)),
      ("complete", JBool (length snapshots <= traceLimit))
    ]
  where
    kept = take traceLimit snapshots
    step printedBefore s =
      JObject
        [ ("calls", JArray [JObject [("function", JString (viewFunction f)), ("index", JInt (toInteger (viewIndex f))), ("ip", JInt (toInteger (viewIp f)))] | f <- snapshotFrames s]),
          ("stack", JArray (maybe [] (map JString . viewStack) (current s))),
          ("locals", JArray (maybe [] (map local . viewLocals) (current s))),
          ("instruction", maybe JNull (JString . instructionText) (snapshotInstruction s)),
          ("line", JInt (toInteger (posLine (snapshotPosition s)))),
          ("column", JInt (toInteger (posColumn (snapshotPosition s)))),
          ("globals", JArray [JArray [JString n, JString v] | (n, v) <- snapshotGlobals s]),
          ("printed", JString (drop printedBefore (snapshotOutput s))),
          ("error", maybe JNull JString (snapshotError s))
        ]
    current s = case snapshotFrames s of
      f : _ -> Just f
      [] -> Nothing
    local (name, value) = JArray [JString name, maybe JNull JString value]
