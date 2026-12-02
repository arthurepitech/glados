-- | From a datum to 'Core': the special forms of part 1, checked as Chez Scheme checks them.
--
-- A whole top-level form is expanded before it runs, so a syntax error anywhere in it stops the
-- program before any of it is evaluated, as in Chez. The expander also works out what Chez's
-- compiler knows statically: which calls have a known procedure (for the wording of arity
-- errors), which lambdas have no free local variable (closures allocated once), and the name a
-- procedure takes from the variable it is bound to.
module Glados.Lisp.Expand
  ( expandTopLevel,
    Globals,
  )
where

import Control.Monad (join)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, runStateT, state)
import Data.Foldable (toList)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Glados.Lisp.Core
import Glados.Lisp.Datum (Datum (..), datumElements, list)
import Glados.Lisp.Error (LispError, syntaxError)
import Glados.Lisp.Printer (writeDatum)

-- | The global variables when the form is expanded: a name still bound to the builtin of that
-- name is a known procedure.
type Globals = Map String Value

-- | Expansion threads the allocation counter: quoted data and string literals are allocated
-- once, when their form is expanded, so each evaluation gives the same object, as in Chez.
type Expand = StateT Int (Either LispError)

failWith :: String -> Expand a
failWith message = lift (Left (syntaxError message))

allocate :: Expand Identity
allocate = state (\n -> (n, n + 1))

-- | What the expander knows at a point of the program.
data Scope = Scope
  { scopeGlobals :: !Globals,
    -- | Local variables, with the arity of the procedure bound to them when it is known.
    scopeLocals :: !(Map String (Maybe Arity)),
    -- | Variables of an enclosing body whose definition has not run when this point runs.
    scopePending :: !(Set String)
  }

-- | Binds local variables: they shadow outer ones, pending definitions included.
bindLocals :: [(String, Maybe Arity)] -> Scope -> Scope
bindLocals bindings scope =
  scope
    { scopeLocals = Map.union (Map.fromList bindings) (scopeLocals scope),
      scopePending = scopePending scope `Set.difference` Set.fromList (map fst bindings)
    }

-- | An expression and the local variables it reads: all of them, and those it may read later,
-- from a procedure it creates.
data Expanded = Expanded
  { core :: !Core,
    freeAll :: !(Set String),
    freeDeferred :: !(Set String)
  }

leaf :: Core -> Expanded
leaf c = Expanded c Set.empty Set.empty

combine :: Core -> [Expanded] -> Expanded
combine c parts = Expanded c (Set.unions (map freeAll parts)) (Set.unions (map freeDeferred parts))

-- | Expands a top-level form with the next free identity; returns the core and the next one.
expandTopLevel :: Globals -> Datum -> Int -> Either LispError (Core, Int)
expandTopLevel globals d = runStateT (topLevel (Scope globals Map.empty Set.empty) d)

topLevel :: Scope -> Datum -> Expand Core
topLevel scope d = case d of
  DList (DSymbol "define" : _) Nothing -> do
    (name, rhs) <- definition scope d
    pure (DefineGlobal name (core rhs))
  DList (DSymbol "begin" : forms) Nothing -> case forms of
    [] -> pure (Const Void)
    first : rest -> Seq <$> traverse (topLevel scope) (first :| rest)
  _ -> core <$> expression scope d

-- | @(define x)@, @(define x e)@ or @(define (f . params) body...)@: the name and its value.
definition :: Scope -> Datum -> Expand (String, Expanded)
definition scope d = case d of
  DList [_, DSymbol name] Nothing -> pure (name, leaf (Const Void))
  DList [_, DSymbol name, rhs] Nothing -> (name,) . nameTail name <$> expression scope rhs
  DList (_ : DList (DSymbol name : params) paramsTail : body@(_ : _)) Nothing ->
    case parameters (DList params paramsTail) of
      Just ps -> (name,) . nameTail name <$> lambda scope (lambdaForm params paramsTail body) ps body
      Nothing -> invalidSyntax d
  _ -> invalidSyntax d
  where
    lambdaForm params paramsTail body = list (DSymbol "lambda" : DList params paramsTail : body)

expression :: Scope -> Datum -> Expand Expanded
expression scope d = case d of
  DInt n -> pure (leaf (Const (Int n)))
  DBool b -> pure (leaf (Const (Bool b)))
  DString text -> leaf . Const <$> stringValue text
  DSymbol name -> variable scope name
  DList (DSymbol keyword : args) Nothing
    | not (Map.member keyword (scopeLocals scope)) -> special keyword args
  DList (_ : _) Nothing -> application scope d
  _ -> invalidSyntax d
  where
    special keyword args = case keyword of
      "quote" -> case args of
        [quoted] -> leaf . Const <$> datumValue quoted
        _ -> invalidSyntax d
      "if" -> case args of
        [c, t] -> conditional c t Nothing
        [c, t, e] -> conditional c t (Just e)
        _ -> invalidSyntax d
      "lambda" -> case args of
        params : body@(_ : _) -> case parameters params of
          Just ps -> lambda scope d ps body
          Nothing -> failWith ("invalid parameter list in " <> writeDatum d)
        _ -> invalidSyntax d
      "let" -> letForm scope d args
      "begin" -> case args of
        first : rest -> do
          parts <- traverse (expression scope) (first :| rest)
          pure (combine (Seq (NonEmpty.map core parts)) (toList parts))
        [] -> invalidSyntax d
      "and" -> logical And args
      "or" -> logical Or args
      "cond" -> condForm scope d args
      "define" -> failWith ("invalid context for definition " <> writeDatum d)
      _
        | keyword `elem` auxiliaryKeywords -> failWith ("misplaced aux keyword " <> writeDatum d)
        | isUnsupported scope keyword -> unsupported keyword
        | otherwise -> application scope d
    conditional c t e = do
      c' <- expression scope c
      t' <- expression scope t
      e' <- traverse (expression scope) e
      pure (combine (If (core c') (core t') (core <$> e')) (c' : t' : toList e'))
    logical make args = do
      parts <- traverse (expression scope) args
      pure (combine (make (map core parts)) parts)

variable :: Scope -> String -> Expand Expanded
variable scope name
  | Map.member name (scopeLocals scope) =
      pure
        Expanded
          { core = if Set.member name (scopePending scope) then Undefined name else Local name,
            freeAll = Set.singleton name,
            freeDeferred = Set.empty
          }
  | name `elem` auxiliaryKeywords = failWith ("misplaced aux keyword " <> name)
  | name `elem` coreKeywords = failWith ("invalid syntax " <> name)
  | isUnsupported scope name = unsupported name
  | otherwise = pure (leaf (Global name))

application :: Scope -> Datum -> Expand Expanded
application scope d = case datumElements d of
  Just (operator : operands) -> do
    operator' <- expression scope operator
    operands' <- traverse (expression scope) operands
    let site = if isJust (knownArity scope (core operator')) then Known d else Unknown
    pure (combine (App site (core operator') (map core operands')) (operator' : operands'))
  _ -> invalidSyntax d

-- | The arity of the procedure an operator evaluates to, when the expander can tell, as
-- Chez's compiler can: a builtin under its own name, a lambda, a local bound to one of them,
-- or a conditional whose test is a constant.
knownArity :: Scope -> Core -> Maybe Arity
knownArity scope c = case c of
  Global name -> case Map.lookup name (scopeGlobals scope) of
    Just (Procedure (Builtin builtin arity)) | builtin == name -> Just arity
    _ -> Nothing
  Local name -> join (Map.lookup name (scopeLocals scope))
  Lam (LambdaSite _ l) -> Just (paramsArity (lambdaParams l))
  If (Const (Bool False)) _ e -> e >>= knownArity scope
  If (Const _) t _ -> knownArity scope t
  _ -> Nothing

lambda :: Scope -> Datum -> Params -> [Datum] -> Expand Expanded
lambda scope form ps@(Params required rest) body = do
  let names = required <> toList rest
      inner = (bindLocals [(n, Nothing) | n <- names] scope) {scopePending = Set.empty}
  (body', bodyFree) <- bodyForms inner form body
  let free = freeAll bodyFree `Set.difference` Set.fromList names
  constant <- if Set.null free then Just <$> allocate else pure Nothing
  pure Expanded {core = Lam (LambdaSite constant (Lambda Nothing ps body')), freeAll = free, freeDeferred = free}

-- | The parameters of a lambda: distinct symbols, possibly with a rest parameter.
parameters :: Datum -> Maybe Params
parameters d = do
  ps@(Params required rest) <- case d of
    DSymbol name -> Just (Params [] (Just name))
    DList items tailEnd -> Params <$> traverse symbolName items <*> traverse symbolName tailEnd
    _ -> Nothing
  let names = required <> toList rest
  if List.nub names == names then Just ps else Nothing
  where
    symbolName (DSymbol name) = Just name
    symbolName _ = Nothing

-- | @(let ((x e) ...) body...)@ and the named @let@.
letForm :: Scope -> Datum -> [Datum] -> Expand Expanded
letForm scope form args = case args of
  DSymbol name : DList bindings Nothing : body@(_ : _) -> do
    pairs <- bindingPairs bindings
    inits <- traverse (expression scope . snd) pairs
    let names = map fst pairs
        loopArity = Arity (length names) (Just (length names))
    loop <- lambda (bindLocals [(name, Just loopArity)] scope) form (Params names Nothing) body
    case nameTail name loop of
      Expanded (Lam site) loopFree _ ->
        let free = Set.delete name loopFree
         in pure (combine (NamedLet name site (map core inits)) (Expanded (Const Void) free free : inits))
      _ -> invalidSyntax form
  bad : DList _ Nothing : _ : _ | isAtom bad -> invalidBound bad
  DList bindings Nothing : body@(_ : _) -> do
    pairs <- bindingPairs bindings
    inits <- traverse (\(name, e) -> nameTail name <$> expression scope e) pairs
    let names = map fst pairs
        inner = bindLocals (zip names (map (knownArity scope . core) inits)) scope
    (body', bodyFree) <- bodyForms inner form body
    let outside s = s `Set.difference` Set.fromList names
        bodyPart = Expanded (Const Void) (outside (freeAll bodyFree)) (outside (freeDeferred bodyFree))
    pure (combine (Let (zip names (map core inits)) body') (bodyPart : inits))
  _ -> invalidSyntax form
  where
    bindingPairs bindings = do
      pairs <- traverse binding bindings
      case map fst pairs List.\\ List.nub (map fst pairs) of
        duplicate : _ -> failWith ("duplicate bound variable " <> duplicate <> " in " <> writeDatum form)
        [] -> pure pairs
    binding b = case b of
      DList [DSymbol name, e] Nothing -> pure (name, e)
      DList [bad, _] Nothing -> invalidBound bad
      _ -> invalidSyntax form
    invalidBound bad = failWith ("invalid bound variable " <> writeDatum bad <> " in " <> writeDatum form)
    isAtom (DList _ _) = False
    isAtom _ = True

condForm :: Scope -> Datum -> [Datum] -> Expand Expanded
condForm scope form clauses = case clauses of
  [] -> invalidSyntax form
  _ -> do
    parts <- traverse clause (zip [1 :: Int ..] clauses)
    pure (combine (Cond (map fst parts)) (concatMap snd parts))
  where
    count = length clauses
    clause (index, c) = case c of
      DList (DSymbol "else" : body) Nothing -> case body of
        first : rest | index == count -> do
          body' <- traverse (expression scope) (first :| rest)
          pure (Else (NonEmpty.map core body'), toList body')
        _ -> failWith "misplaced aux keyword else"
      DList [test, DSymbol "=>", receiver] Nothing -> do
        test' <- expression scope test
        receiver' <- expression scope receiver
        pure (Arrow (core test') (core receiver'), [test', receiver'])
      DList (_ : DSymbol "=>" : _) Nothing -> failWith "misplaced aux keyword =>"
      DList (test : body) Nothing -> do
        test' <- expression scope test
        body' <- traverse (expression scope) body
        pure (Test (core test') (map core body'), test' : body')
      _ -> invalidSyntax form

-- | A body: internal definitions, then at least one expression; @begin@ forms are spliced into
-- it. Also returns the local variables it reads from outside, all and deferred.
bodyForms :: Scope -> Datum -> [Datum] -> Expand (Body, Expanded)
bodyForms scope form forms = do
  let (definitions, expressions) = span isDefinition (concatMap splice forms)
  case filter isDefinition expressions of
    misplaced : _ -> failWith ("invalid context for definition " <> writeDatum misplaced)
    [] -> pure ()
  case expressions of
    [] -> failWith ("no expressions in body " <> writeDatum form)
    first : rest -> do
      targets <- traverse definitionTarget definitions
      let names = map fst targets
      case names List.\\ List.nub names of
        duplicate : _ -> failWith ("multiple definitions for " <> duplicate <> " in body " <> writeDatum form)
        [] -> pure ()
      let inner = bindLocals [(name, definedArity rhs) | (name, rhs) <- targets] scope
      rhss <-
        traverse
          (\(index, d) -> snd <$> definition inner {scopePending = Set.fromList (drop index names)} d)
          (zip [0 ..] definitions)
      exprs <- traverse (expression inner) (first :| rest)
      let deferred = Set.unions (map freeDeferred rhss)
          kind (_, rhs) name
            | isLambdaDefinition rhs = Procedural
            | Set.member name deferred = Celled
            | otherwise = Plain
          defs = zipWith3 (\target name rhs -> Definition name (kind target name) (core rhs)) targets names rhss
          everything = combine (Const Void) (rhss <> toList exprs)
          outside s = s `Set.difference` Set.fromList names
      pure (Body defs (NonEmpty.map core exprs), Expanded (Const Void) (outside (freeAll everything)) (outside (freeDeferred everything)))
  where
    splice d = case d of
      DList (DSymbol "begin" : inner) Nothing -> concatMap splice inner
      _ -> [d]
    isDefinition d = case d of
      DList (DSymbol "define" : _) Nothing -> True
      _ -> False

-- | The name an internal definition binds and its right-hand side as written, its shape
-- checked as at top level.
definitionTarget :: Datum -> Expand (String, Maybe Datum)
definitionTarget d = case d of
  DList [_, DSymbol name] Nothing -> pure (name, Nothing)
  DList [_, DSymbol name, rhs] Nothing -> pure (name, Just rhs)
  DList (_ : DList (DSymbol name : params) paramsTail : (_ : _)) Nothing ->
    pure (name, Just (list [DSymbol "lambda", DList params paramsTail]))
  _ -> invalidSyntax d

isLambdaDefinition :: Maybe Datum -> Bool
isLambdaDefinition rhs = case rhs of
  Just (DList (DSymbol "lambda" : _ : _) Nothing) -> True
  _ -> False

definedArity :: Maybe Datum -> Maybe Arity
definedArity rhs = case rhs of
  Just (DList (DSymbol "lambda" : params : _) Nothing) -> paramsArity <$> parameters params
  _ -> Nothing

-- | Gives the name of a binding to the anonymous lambdas the expression evaluates to, as Chez
-- names the procedure of @(define g (if c (lambda ...) ...))@ @g@.
nameTail :: String -> Expanded -> Expanded
nameTail name e = e {core = go (core e)}
  where
    go c = case c of
      Lam (LambdaSite k l) | Nothing <- lambdaName l -> Lam (LambdaSite k l {lambdaName = Just name})
      If t a b -> If t (go a) (go <$> b)
      Seq forms -> Seq (onLast forms)
      Let bindings body -> Let bindings (inBody body)
      NamedLet loop (LambdaSite k l) args -> NamedLet loop (LambdaSite k l {lambdaBody = inBody (lambdaBody l)}) args
      And args -> And (onLastList args)
      Or args -> Or (onLastList args)
      Cond clauses -> Cond (map inClause clauses)
      App site (Lam (LambdaSite k l)) args -> App site (Lam (LambdaSite k l {lambdaBody = inBody (lambdaBody l)})) args
      _ -> c
    inBody (Body defs exprs) = Body defs (onLast exprs)
    onLast (first :| rest) = case NonEmpty.nonEmpty rest of
      Nothing -> go first :| []
      Just more -> first NonEmpty.<| onLast more
    onLastList forms = maybe [] (toList . onLast) (NonEmpty.nonEmpty forms)
    inClause clause = case clause of
      Test t body -> Test t (onLastList body)
      Else body -> Else (onLast body)
      other -> other

-- | A quoted datum as a value, its pairs and strings allocated now.
datumValue :: Datum -> Expand Value
datumValue d = case d of
  DInt n -> pure (Int n)
  DBool b -> pure (Bool b)
  DSymbol name -> pure (Symbol name)
  DString text -> stringValue text
  DList items tailEnd -> do
    end <- maybe (pure Nil) datumValue tailEnd
    foldr (\item rest -> Pair <$> allocate <*> datumValue item <*> rest) (pure end) items

-- | The empty string is one shared object in Chez; other strings are allocated.
stringValue :: String -> Expand Value
stringValue text
  | null text = pure (Str 0 "")
  | otherwise = (`Str` text) <$> allocate

invalidSyntax :: Datum -> Expand a
invalidSyntax d = failWith ("invalid syntax " <> writeDatum d)

unsupported :: String -> Expand a
unsupported keyword = failWith (keyword <> " is not supported by GLaDOS")

-- | A keyword of Chez that GLaDOS does not implement, unless the program defined a global of
-- that name.
isUnsupported :: Scope -> String -> Bool
isUnsupported scope name = name `elem` unsupportedKeywords && not (Map.member name (scopeGlobals scope))

coreKeywords :: [String]
coreKeywords = ["quote", "if", "define", "lambda", "let", "begin", "and", "or", "cond"]

auxiliaryKeywords :: [String]
auxiliaryKeywords = ["else", "=>"]

-- | Syntax of Chez Scheme that GLaDOS does not implement: refused by name, never read as a
-- call to an unbound variable.
unsupportedKeywords :: [String]
unsupportedKeywords =
  [ "set!",
    "let*",
    "letrec",
    "letrec*",
    "let-values",
    "case",
    "case-lambda",
    "when",
    "unless",
    "do",
    "delay",
    "quasiquote",
    "unquote",
    "unquote-splicing",
    "define-syntax",
    "let-syntax",
    "letrec-syntax",
    "syntax-rules",
    "define-record-type"
  ]
