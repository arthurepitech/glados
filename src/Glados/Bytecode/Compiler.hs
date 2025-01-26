-- | The compiler of part 2: from the syntax tree to bytecode.
--
-- Each function becomes a list of stack-machine instructions. Names are resolved here, once:
-- a local slot, a value captured by the closure, the function itself, or a global looked up
-- at run time. A call whose result is returned becomes a 'TailCall', so recursion in tail
-- position runs in constant space.
module Glados.Bytecode.Compiler
  ( compileProgram,
  )
where

import Control.Monad (forM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, execStateT, get, gets, modify', put, runStateT)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Glados.Bytecode.Instruction
import Glados.Lang.Check (checkProgram, localNames)
import Glados.Lang.Position (LangError (..), Pos, Stage (..), noPos)
import Glados.Lang.Syntax hiding (Program)

-- | Constants are shared by value; floats by their bits, so that -0.0 stays apart from 0.0.
data ConstantKey = KeyInt !Integer | KeyFloat !Word64 | KeyStr !String
  deriving (Eq, Ord)

data Pools = Pools
  { poolConstants :: !(Map ConstantKey Int),
    poolNames :: !(Map String Int),
    poolFunctions :: !(IntMap Function),
    poolNextFunction :: !Int
  }

type Compile = StateT Pools (Either LangError)

-- | Where a function's names live, and the scopes around it. The top level has no local
-- names: its variables are globals.
data Scope = Scope
  { scopeTopLevel :: !Bool,
    scopeSelf :: !(Maybe Name),
    scopeLocals :: !(Map Name Int),
    scopeCaptures :: !(Map Name Int),
    scopeOuter :: !(Maybe Scope)
  }

-- | Code with symbolic labels, resolved to addresses once the function is complete.
data Item = Emit !Pos !Instr | Mark !Int

data Generator = Generator
  { genItems :: ![Item],
    genNextLabel :: !Int,
    genHidden :: ![String],
    genFirstHidden :: !Int,
    -- | Where @continue@ and @break@ jump in the innermost loop.
    genLoop :: !(Maybe (Int, Int))
  }

type Gen = StateT Generator Compile

-- | Compiles a checked program; the name of the source goes into the bytecode for messages.
compileProgram :: String -> [Stmt] -> Either LangError Program
compileProgram source program = do
  checkProgram program
  pools <- execStateT compileMain (Pools Map.empty Map.empty IntMap.empty 1)
  pure
    Program
      { programSource = source,
        programConstants = map constantOf (inIndexOrder (poolConstants pools)),
        programNames = inIndexOrder (poolNames pools),
        programFunctions = IntMap.elems (poolFunctions pools)
      }
  where
    compileMain = do
      let scope = Scope True Nothing Map.empty Map.empty Nothing
      function <- generate scope "<main>" 0 [] (mapM_ (statement scope) program >> emit noPos PushNone >> emit noPos Return)
      modify' (\p -> p {poolFunctions = IntMap.insert mainFunction function (poolFunctions p)})
    constantOf key = case key of
      KeyInt n -> CInt n
      KeyFloat bits -> CFloat (castWord64ToDouble bits)
      KeyStr str -> CStr str

-- | The keys of a numbering, by their number.
inIndexOrder :: Map k Int -> [k]
inIndexOrder numbering = map fst (List.sortOn snd (Map.toList numbering))

-- | Generates a function's code in a fresh generator and resolves its labels.
generate :: Scope -> Name -> Int -> [Name] -> Gen () -> Compile Function
generate scope name params captures body = do
  let named = Map.size (scopeLocals scope)
  ((), final) <- runStateT body (Generator [] 0 [] named Nothing)
  let items = reverse (genItems final)
      (addresses, _) = foldl place (Map.empty, 0 :: Int) items
      place (labels, address) item = case item of
        Mark l -> (Map.insert l address labels, address)
        Emit _ _ -> (labels, address + 1)
      addressOf l = Map.findWithDefault 0 l addresses
      code = [(pos, relabel addressOf instr) | Emit pos instr <- items]
      localNamesInOrder = inIndexOrder (scopeLocals scope) <> reverse (genHidden final)
  pure
    Function
      { functionName = name,
        functionParams = params,
        functionLocals = localNamesInOrder,
        functionCaptures = captures,
        functionCode = map snd code,
        functionPositions = map fst code
      }

relabel :: (Int -> Int) -> Instr -> Instr
relabel addressOf instr = case instr of
  Jump l -> Jump (addressOf l)
  JumpIfFalse c l -> JumpIfFalse c (addressOf l)
  JumpIfTrue c l -> JumpIfTrue c (addressOf l)
  ForNext list counter l -> ForNext list counter (addressOf l)
  _ -> instr

emit :: Pos -> Instr -> Gen ()
emit pos instr = modify' (\g -> g {genItems = Emit pos instr : genItems g})

label :: Gen Int
label = do
  g <- get
  put g {genNextLabel = genNextLabel g + 1}
  pure (genNextLabel g)

mark :: Int -> Gen ()
mark l = modify' (\g -> g {genItems = Mark l : genItems g})

-- | A slot for the hidden state of a @for@ loop.
hidden :: String -> Gen Int
hidden what = do
  g <- get
  let slot = genFirstHidden g + length (genHidden g)
  put g {genHidden = ("$" <> what <> show slot) : genHidden g}
  pure slot

constant :: ConstantKey -> Gen Int
constant key = lift $ do
  pools <- get
  case Map.lookup key (poolConstants pools) of
    Just i -> pure i
    Nothing -> do
      let i = Map.size (poolConstants pools)
      put pools {poolConstants = Map.insert key i (poolConstants pools)}
      pure i

globalName :: Name -> Gen Int
globalName name = lift $ do
  pools <- get
  case Map.lookup name (poolNames pools) of
    Just i -> pure i
    Nothing -> do
      let i = Map.size (poolNames pools)
      put pools {poolNames = Map.insert name i (poolNames pools)}
      pure i

-- | How a name is reached from a scope.
data Resolved = InLocal !Int | InCapture !Int | IsSelf | InGlobal

resolve :: Scope -> Name -> Resolved
resolve scope name
  | scopeTopLevel scope = InGlobal
  | Just slot <- Map.lookup name (scopeLocals scope) = InLocal slot
  | scopeSelf scope == Just name = IsSelf
  | Just i <- Map.lookup name (scopeCaptures scope) = InCapture i
  | otherwise = InGlobal

load :: Scope -> Pos -> Name -> Gen ()
load scope pos name = case resolve scope name of
  InLocal slot -> emit pos (LoadLocal slot)
  InCapture i -> emit pos (LoadCapture i)
  IsSelf -> emit pos LoadSelf
  InGlobal -> globalName name >>= emit pos . LoadGlobal

store :: Scope -> Pos -> Name -> Gen ()
store scope pos name = case resolve scope name of
  InLocal slot -> emit pos (StoreLocal slot)
  _ -> globalName name >>= emit pos . StoreGlobal

-- | Compiles a nested function and emits the instruction that makes its closure here.
closure :: Scope -> Pos -> Name -> Maybe Name -> [Name] -> Either Expr [Stmt] -> Gen ()
closure outer pos name self params body = do
  let locals = either (const params) (localNames params) body
      bound = Set.fromList locals <> maybe Set.empty Set.singleton self
      free = either expressionNames statementNames body `Set.difference` bound
      -- The free names bound by a function around: what the closure captures, and from where.
      captured = [(n, source) | n <- Set.toAscList free, Just source <- [captureFrom outer n]]
      captures = map fst captured
      scope =
        Scope
          { scopeTopLevel = False,
            scopeSelf = self,
            scopeLocals = Map.fromList (zip locals [0 ..]),
            scopeCaptures = Map.fromList (zip captures [0 ..]),
            scopeOuter = Just outer
          }
  index <- lift $ do
    pools <- get
    put pools {poolNextFunction = poolNextFunction pools + 1}
    pure (poolNextFunction pools)
  function <- lift $ generate scope name (length params) captures $ case body of
    Left e -> tailExpression scope e
    Right stmts -> mapM_ (statement scope) stmts >> emit pos PushNone >> emit pos Return
  lift (modify' (\p -> p {poolFunctions = IntMap.insert index function (poolFunctions p)}))
  emit pos (MakeClosure index (map snd captured))

-- | Where a closure made in this scope takes a name from, when a function around binds it;
-- 'Nothing' for a global.
captureFrom :: Scope -> Name -> Maybe Capture
captureFrom scope name
  | scopeTopLevel scope = Nothing
  | otherwise = case resolve scope name of
      InLocal slot -> Just (FromLocal slot)
      InCapture i -> Just (FromCapture i)
      IsSelf -> Just FromSelf
      InGlobal -> Nothing

-- | The names an expression reads, including those read by the functions it creates.
expressionNames :: Expr -> Set Name
expressionNames e = case e of
  ELit _ _ -> Set.empty
  EVar _ name -> Set.singleton name
  EList _ items -> foldMap expressionNames items
  ECall _ f args -> expressionNames f <> foldMap expressionNames args
  EIndex _ a i -> expressionNames a <> expressionNames i
  ESlice _ a l u -> expressionNames a <> foldMap expressionNames l <> foldMap expressionNames u
  EUnary _ _ a -> expressionNames a
  EBinary _ _ a b -> expressionNames a <> expressionNames b
  EAnd _ a b -> expressionNames a <> expressionNames b
  EOr _ a b -> expressionNames a <> expressionNames b
  ECond _ c a b -> expressionNames c <> expressionNames a <> expressionNames b
  ELambda _ params body -> expressionNames body `Set.difference` Set.fromList params

statementNames :: [Stmt] -> Set Name
statementNames = foldMap stmt
  where
    stmt s = case s of
      SExpr e -> expressionNames e
      SAssign _ _ e -> expressionNames e
      SAssignIndex _ name i e -> Set.insert name (expressionNames i <> expressionNames e)
      SIf _ c t e -> expressionNames c <> statementNames t <> statementNames e
      SWhile _ c b -> expressionNames c <> statementNames b
      SFor _ _ e b -> expressionNames e <> statementNames b
      SDef _ name params body -> statementNames body `Set.difference` Set.fromList (name : localNames params body)
      SReturn _ e -> foldMap expressionNames e
      _ -> Set.empty

statement :: Scope -> Stmt -> Gen ()
statement scope s = case s of
  SExpr e -> expression scope e >> emit (exprPos e) Pop
  SAssign pos name e -> expression scope e >> store scope pos name
  SAssignIndex pos name i e -> do
    expression scope e
    expression scope i
    load scope pos name
    emit pos SetIndex
    store scope pos name
  SIf pos test consequent alternative -> do
    elseLabel <- label
    end <- label
    expression scope test
    emit pos (JumpIfFalse ForIf elseLabel)
    mapM_ (statement scope) consequent
    emit pos (Jump end)
    mark elseLabel
    mapM_ (statement scope) alternative
    mark end
  SWhile pos test body -> do
    start <- label
    end <- label
    mark start
    expression scope test
    emit pos (JumpIfFalse ForWhile end)
    inLoop start end (mapM_ (statement scope) body)
    emit pos (Jump start)
    mark end
  SFor pos name iterable body -> do
    list <- hidden "list"
    counter <- hidden "counter"
    next <- label
    end <- label
    expression scope iterable
    emit pos Elements
    emit pos (StoreLocal list)
    zero <- constant (KeyInt 0)
    emit pos (PushConst zero)
    emit pos (StoreLocal counter)
    mark next
    emit pos (ForNext list counter end)
    store scope pos name
    inLoop next end (mapM_ (statement scope) body)
    emit pos (Jump next)
    mark end
  SDef pos name params body -> do
    closure scope pos name (if scopeTopLevel scope then Nothing else Just name) params (Right body)
    store scope pos name
  SReturn pos Nothing -> emit pos PushNone >> emit pos Return
  SReturn _ (Just e) -> tailExpression scope e
  SPass -> pure ()
  SBreak pos -> loopTarget pos snd
  SContinue pos -> loopTarget pos fst
  SFixity {} -> pure ()
  where
    inLoop :: Int -> Int -> Gen () -> Gen ()
    inLoop continueTo breakTo action = do
      saved <- gets genLoop
      modify' (\g -> g {genLoop = Just (continueTo, breakTo)})
      action
      modify' (\g -> g {genLoop = saved})
    loopTarget pos which =
      gets genLoop >>= \case
        Just targets -> emit pos (Jump (which targets))
        Nothing -> lift (lift (Left (LangError CompileStage pos "break or continue outside a loop")))

-- | An expression whose value the function returns.
tailExpression :: Scope -> Expr -> Gen ()
tailExpression scope e = case e of
  ECall pos callee args -> do
    expression scope callee
    mapM_ (expression scope) args
    emit pos (TailCall (length args))
  _ -> expression scope e >> emit (exprPos e) Return

expression :: Scope -> Expr -> Gen ()
expression scope e = case e of
  ELit pos literal -> case literal of
    LInt n -> constant (KeyInt n) >>= emit pos . PushConst
    LFloat d -> constant (KeyFloat (castDoubleToWord64 d)) >>= emit pos . PushConst
    LStr str -> constant (KeyStr str) >>= emit pos . PushConst
    LBool b -> emit pos (PushBool b)
    LNone -> emit pos PushNone
  EVar pos name -> load scope pos name
  EList pos items -> mapM_ (expression scope) items >> emit pos (MakeList (length items))
  ECall pos callee args -> do
    expression scope callee
    mapM_ (expression scope) args
    emit pos (Call (length args))
  EIndex pos base i -> expression scope base >> expression scope i >> emit pos Index
  ESlice pos base lower upper -> do
    expression scope base
    forM_ lower (expression scope)
    forM_ upper (expression scope)
    emit pos (Slice (isJust lower) (isJust upper))
  EUnary pos op operand -> expression scope operand >> emit pos (Unary op)
  EBinary pos op lhs rhs -> expression scope lhs >> expression scope rhs >> emit pos (Binary op)
  EAnd pos lhs rhs -> shortCircuit pos ForAnd JumpIfFalse False lhs rhs
  EOr pos lhs rhs -> shortCircuit pos ForOr JumpIfTrue True lhs rhs
  ECond pos test consequent alternative -> do
    elseLabel <- label
    end <- label
    expression scope test
    emit pos (JumpIfFalse ForIf elseLabel)
    expression scope consequent
    emit pos (Jump end)
    mark elseLabel
    expression scope alternative
    mark end
  ELambda pos params body -> closure scope pos "<lambda>" Nothing params (Left body)
  where
    -- The left operand decides when it equals the value that stops: that value is the result.
    shortCircuit pos construct jump stop lhs rhs = do
      decided <- label
      end <- label
      expression scope lhs
      emit pos (jump construct decided)
      expression scope rhs
      emit pos (CheckBool construct)
      emit pos (Jump end)
      mark decided
      emit pos (PushBool stop)
      mark end
