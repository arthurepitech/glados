-- | The evaluator of part 1: a CEK machine (control, environment, continuation).
--
-- The continuation is a list of frames on the heap, not Haskell's stack: a call in tail
-- position pushes nothing, so loops written as tail calls run in constant space, as Scheme
-- requires, and deep recursion is bounded by 'maxDepth' rather than by the stack. The machine
-- yields what it prints as it runs ('Emit'), so a program that loops forever still streams its
-- output.
module Glados.Lisp.Eval
  ( Machine (..),
    Run (..),
    initialMachine,
    evaluate,
    maxDepth,
  )
where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Traversable (mapAccumL)
import Glados.Lisp.Builtins (Effect (..), builtins, callBuiltin, truthy)
import Glados.Lisp.Core
import Glados.Lisp.Error (LispError (..))
import Glados.Lisp.Printer (write, writeDatum)

data Machine = Machine
  { machineGlobals :: !(Map String Value),
    -- | The cells of internal definitions read by procedures; 'Nothing' until defined.
    machineCells :: !(IntMap (Maybe Value)),
    -- | The next free identity (see 'Identity'). Identities start at 1.
    machineNext :: !Int
  }

-- | A running evaluation: output as it is produced, then the value or the error.
data Run
  = Emit !String Run
  | Finished !(Either LispError (Value, Machine))

-- | The globals hold the builtins.
initialMachine :: Machine
initialMachine =
  Machine
    { machineGlobals = Map.fromList [(name, Procedure (Builtin name arity)) | (name, arity) <- builtins],
      machineCells = IntMap.empty,
      machineNext = 1
    }

-- | How many frames may wait at once: deep enough for any recursion over 100,000 elements,
-- small enough to stop a runaway recursion before memory runs out.
maxDepth :: Int
maxDepth = 1000000

data Control = Eval !Core !Env | Return !Value

data Frame
  = FIf !Env !Core !(Maybe Core)
  | -- | Operator and operands evaluated so far (last first), and those left.
    FApp !CallSite !Env ![Value] ![Core]
  | FSeq !Env !(NonEmpty Core)
  | FDefineGlobal !String
  | FLet !Env ![(String, Value)] !String ![(String, Core)] !Body
  | FNamedLet !Env !String !LambdaSite ![Value] ![Core]
  | FAnd !Env !(NonEmpty Core)
  | FOr !Env !(NonEmpty Core)
  | FCond !Env !Clause ![Clause]
  | FArrow !Value
  | FDefinition !Env !String !DefinitionKind ![Definition] !(NonEmpty Core)

-- | Evaluates a top-level form.
evaluate :: Machine -> Core -> Run
evaluate machine c = run machine (Eval c Map.empty) [] 0

run :: Machine -> Control -> [Frame] -> Int -> Run
run !machine control frames !depth
  | depth > maxDepth = failure (LispError Nothing ("recursion too deep: more than " <> show maxDepth <> " evaluations pending"))
  | otherwise = case control of
      Eval c env -> step machine c env frames depth
      Return value -> case frames of
        [] -> Finished (Right (value, machine))
        frame : rest -> continue machine value frame rest (depth - 1)

failure :: LispError -> Run
failure = Finished . Left

push :: Machine -> Core -> Env -> Frame -> [Frame] -> Int -> Run
push machine c env frame frames depth = run machine (Eval c env) (frame : frames) (depth + 1)

step :: Machine -> Core -> Env -> [Frame] -> Int -> Run
step machine c env frames depth = case c of
  Const value -> back value
  Global name -> case Map.lookup name (machineGlobals machine) of
    Just value -> back value
    Nothing -> failure (LispError Nothing ("variable " <> name <> " is not bound"))
  Local name -> case Map.lookup name env of
    Just (Direct value) -> back value
    Just (Cell cell) | Just (Just value) <- IntMap.lookup cell (machineCells machine) -> back value
    _ -> undefinedVariable name
  Undefined name -> undefinedVariable name
  If test consequent alternative -> push machine test env (FIf env consequent alternative) frames depth
  Lam site ->
    let (procedure, machine') = closure machine site env
     in run machine' (Return procedure) frames depth
  App site operator operands -> push machine operator env (FApp site env [] operands) frames depth
  DefineGlobal name rhs -> push machine rhs env (FDefineGlobal name) frames depth
  Let [] body -> enterBody machine env body frames depth
  Let ((name, rhs) : rest) body -> push machine rhs env (FLet env [] name rest body) frames depth
  NamedLet name site [] -> loopStart machine env name site [] frames depth
  NamedLet name site (first : rest) -> push machine first env (FNamedLet env name site [] rest) frames depth
  Seq forms -> evalSequence machine env forms frames depth
  And [] -> back (Bool True)
  And (first : rest) -> chain FAnd first rest
  Or [] -> back (Bool False)
  Or (first : rest) -> chain FOr first rest
  Cond [] -> back Void
  Cond (clause : rest) -> case clause of
    Else body -> evalSequence machine env body frames depth
    Test test _ -> push machine test env (FCond env clause rest) frames depth
    Arrow test _ -> push machine test env (FCond env clause rest) frames depth
  where
    back value = run machine (Return value) frames depth
    chain frame first rest = case NonEmpty.nonEmpty rest of
      Nothing -> run machine (Eval first env) frames depth
      Just more -> push machine first env (frame env more) frames depth

continue :: Machine -> Value -> Frame -> [Frame] -> Int -> Run
continue machine value frame frames depth = case frame of
  FIf env consequent alternative
    | truthy value -> run machine (Eval consequent env) frames depth
    | otherwise -> maybe (back Void) (\e -> run machine (Eval e env) frames depth) alternative
  FApp site env done todo -> case todo of
    [] -> case reverse (value : done) of
      operator : args -> apply machine site operator args frames depth
      [] -> back Void
    next : rest -> push machine next env (FApp site env (value : done) rest) frames depth
  FSeq env forms -> evalSequence machine env forms frames depth
  FDefineGlobal name ->
    run machine {machineGlobals = Map.insert name value (machineGlobals machine)} (Return Void) frames depth
  FLet env done name todo body -> case todo of
    [] -> enterBody machine (bindAll ((name, value) : done) env) body frames depth
    (next, rhs) : rest -> push machine rhs env (FLet env ((name, value) : done) next rest body) frames depth
  FNamedLet env name site done todo -> case todo of
    [] -> loopStart machine env name site (reverse (value : done)) frames depth
    next : rest -> push machine next env (FNamedLet env name site (value : done) rest) frames depth
  FAnd env rest
    | truthy value -> sequenceLogical FAnd env rest
    | otherwise -> back value
  FOr env rest
    | truthy value -> back value
    | otherwise -> sequenceLogical FOr env rest
  FCond env clause rest -> case clause of
    _ | not (truthy value) -> run machine (Eval (Cond rest) env) frames depth
    Test _ [] -> back value
    Test _ (first : more) -> evalSequence machine env (first :| more) frames depth
    Arrow _ receiver -> push machine receiver env (FArrow value) frames depth
    Else body -> evalSequence machine env body frames depth
  FArrow tested -> apply machine Unknown value [tested] frames depth
  FDefinition env name kind rest exprs -> case kind of
    Celled
      | Just (Cell cell) <- Map.lookup name env ->
          definitions machine {machineCells = IntMap.insert cell (Just value) (machineCells machine)} env rest exprs frames depth
    _ -> definitions machine (Map.insert name (Direct value) env) rest exprs frames depth
  where
    back v = run machine (Return v) frames depth
    sequenceLogical make env (first :| rest) = case NonEmpty.nonEmpty rest of
      Nothing -> run machine (Eval first env) frames depth
      Just more -> push machine first env (make env more) frames depth

-- | The forms of a sequence, the last in tail position.
evalSequence :: Machine -> Env -> NonEmpty Core -> [Frame] -> Int -> Run
evalSequence machine env (first :| rest) frames depth = case NonEmpty.nonEmpty rest of
  Nothing -> run machine (Eval first env) frames depth
  Just more -> push machine first env (FSeq env more) frames depth

apply :: Machine -> CallSite -> Value -> [Value] -> [Frame] -> Int -> Run
apply machine site operator args frames depth = case operator of
  Procedure (Builtin name arity)
    | not (accepts arity count) -> failure (arityError site operator count)
    | otherwise -> case callBuiltin name args (machineNext machine) of
        Left err -> failure err
        Right (Effect value next output) ->
          let continuation = run machine {machineNext = next} (Return value) frames depth
           in if null output then continuation else Emit output continuation
  Procedure (Closure _ l env)
    | not (accepts (paramsArity (lambdaParams l)) count) -> failure (arityError site operator count)
    | otherwise ->
        let (bound, machine') = bindParams machine (lambdaParams l) args env
         in enterBody machine' bound (lambdaBody l) frames depth
  _ -> failure (LispError Nothing ("attempt to apply non-procedure " <> write operator))
  where
    count = length args

-- | Chez quotes the call when it knew the procedure, and names the procedure otherwise.
arityError :: CallSite -> Value -> Int -> LispError
arityError site operator count = LispError Nothing $ case site of
  Known form -> "incorrect argument count in call " <> writeDatum form
  Unknown -> "incorrect number of arguments " <> show count <> " to " <> write operator

bindParams :: Machine -> Params -> [Value] -> Env -> (Env, Machine)
bindParams machine (Params required rest) args env =
  let fixed = zip required args
      extra = drop (length required) args
      next = machineNext machine
      restList = foldr (\(i, v) acc -> Pair i v acc) Nil (zip [next ..] extra)
      bound = bindAll (reverse fixed) env
   in case rest of
        Nothing -> (bound, machine)
        Just name -> (Map.insert name (Direct restList) bound, machine {machineNext = next + length extra})

-- | Binds evaluated variables, given last first.
bindAll :: [(String, Value)] -> Env -> Env
bindAll pairs env = foldr (\(name, value) acc -> Map.insert name (Direct value) acc) env (reverse pairs)

-- | A procedure from a lambda expression: the constant one when it has no free local variable.
closure :: Machine -> LambdaSite -> Env -> (Value, Machine)
closure machine (LambdaSite constant l) env = case constant of
  Just identity -> (Procedure (Closure identity l env), machine)
  Nothing -> (Procedure (Closure (machineNext machine) l env), machine {machineNext = machineNext machine + 1})

-- | Starts a named let: the loop procedure, bound to its name inside itself, then the call.
loopStart :: Machine -> Env -> String -> LambdaSite -> [Value] -> [Frame] -> Int -> Run
loopStart machine env name (LambdaSite constant l) args frames depth =
  let identity = fromMaybe (machineNext machine) constant
      machine' = maybe machine {machineNext = identity + 1} (const machine) constant
      loop = Procedure (Closure identity l inner)
      inner = Map.insert name (Direct loop) env
   in apply machine' Unknown loop args frames depth

-- | Runs a body: its internal definitions with letrec* semantics, then its expressions. The
-- procedures defined are bound first, all closing over the same environment; the cells of
-- the values they read are allocated empty; then the other values are computed in order.
enterBody :: Machine -> Env -> Body -> [Frame] -> Int -> Run
enterBody machine env (Body defs exprs) frames depth = case defs of
  [] -> evalSequence machine env exprs frames depth
  _ ->
    let celled = [name | Definition name Celled _ <- defs]
        firstCell = maybe 0 ((+ 1) . fst) (IntMap.lookupMax (machineCells machine))
        cellIds = zip celled [firstCell ..]
        withCells = foldr (\(name, cell) acc -> Map.insert name (Cell cell) acc) env cellIds
        cells = foldr (\(_, cell) acc -> IntMap.insert cell Nothing acc) (machineCells machine) cellIds
        procedures = [(name, site) | Definition name Procedural (Lam site) <- defs]
        (next, identities) = mapAccumL identityOf (machineNext machine) [site | (_, site) <- procedures]
        withProcedures = foldr bindProcedure withCells (zip procedures identities)
        bindProcedure ((name, LambdaSite _ l), identity) = Map.insert name (Direct (Procedure (Closure identity l withProcedures)))
        values = [d | d@(Definition _ kind rhs) <- defs, not (isProcedure kind rhs)]
     in definitions machine {machineCells = cells, machineNext = next} withProcedures values exprs frames depth
  where
    isProcedure Procedural (Lam _) = True
    isProcedure _ _ = False
    identityOf n site = case site of
      LambdaSite (Just identity) _ -> (n, identity)
      LambdaSite Nothing _ -> (n + 1, n)

-- | The value definitions of a body, in order, then its expressions.
definitions :: Machine -> Env -> [Definition] -> NonEmpty Core -> [Frame] -> Int -> Run
definitions machine env defs exprs frames depth = case defs of
  [] -> evalSequence machine env exprs frames depth
  Definition name kind rhs : rest -> push machine rhs env (FDefinition env name kind rest exprs) frames depth

undefinedVariable :: String -> Run
undefinedVariable name = failure (LispError Nothing ("attempt to reference undefined variable " <> name))
