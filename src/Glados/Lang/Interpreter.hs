-- | The reference interpreter of part 2: it walks the syntax tree with environments of names.
--
-- It is the simplest reading of the language, kept to check the compiler and the virtual
-- machine against: the tests run generated programs through both and compare everything they
-- print. Scoping follows Python's rule (a name assigned in a function is local to it); a nested
-- function sees the variables around it as they are when its @def@ runs, and itself.
module Glados.Lang.Interpreter
  ( interpret,
    Limits (..),
    unlimited,
    maxCallDepth,
  )
where

import Control.Monad (void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, catchE, runExceptT, throwE)
import Control.Monad.Trans.State.Strict qualified as State
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Glados.Common.Output (Output (..), failureStatus)
import Glados.Lang.Check (checkProgram, localNames)
import Glados.Lang.Position (LangError (..), Pos, Stage (..), renderLangError)
import Glados.Lang.Syntax
import Glados.Lang.Value
import System.Exit (ExitCode (..))

-- | A budget of steps, so that tests can run programs that might not end.
newtype Limits = Limits {limitFuel :: Maybe Int}

unlimited :: Limits
unlimited = Limits Nothing

-- | Calls that may be waiting for their result at once; a call in tail position replaces its
-- caller and does not count. The virtual machine has the same limit.
maxCallDepth :: Int
maxCallDepth = 100000

data Closure = Closure
  { closureName :: !Name,
    -- | A function defined inside another one sees itself under its name.
    closureSelf :: !(Maybe Name),
    closureParams :: ![Name],
    closureBody :: !(Either Expr [Stmt]),
    closureLocals :: ![Name],
    closureCaptured :: !(Map Name (Maybe V))
  }

type V = Value Closure

-- | The variables of a running function; at top level there is none: names are global.
data Frame = Frame
  { frameLocals :: !(Map Name (Maybe V)),
    frameCaptured :: !(Map Name (Maybe V))
  }

data Machine = Machine
  { stGlobals :: !(Map Name V),
    stFrame :: !(Maybe Frame),
    stInput :: Input,
    stOutput :: ![String],
    stFuel :: !(Maybe Int),
    stDepth :: !Int
  }

data Signal = Failed !LangError | Returned !V | Broke | Continued

-- | Signals keep the state: a loop goes on after a @break@ with what the body changed.
type Eval = ExceptT Signal (State.State Machine)

gets :: (Machine -> a) -> Eval a
gets = lift . State.gets

modify :: (Machine -> Machine) -> Eval ()
modify = lift . State.modify'

signal :: Signal -> Eval a
signal = throwE

-- | Runs an action and gives the signal it stopped with, if any.
catching :: Eval a -> Eval (Either Signal a)
catching action = (Right <$> action) `catchE` (pure . Left)

failAt :: Pos -> String -> Eval a
failAt pos message = signal (Failed (LangError RuntimeStage pos message))

orFail :: Pos -> Either String a -> Eval a
orFail pos = either (failAt pos) pure

-- | Runs a program on its standard input; the name of the source appears in error messages.
interpret :: Limits -> String -> Program -> Input -> Output
interpret limits source program input = case checkProgram program of
  Left err -> Err (renderLangError source err <> "\n") (Done failureStatus)
  Right () ->
    let (result, final) = State.runState (runExceptT (mapM_ exec program)) (Machine initialGlobals Nothing input [] (limitFuel limits) 1)
        printed = concat (reverse (stOutput final))
        written = if null printed then id else Out printed
     in written $ case result of
          Left (Failed err) -> Err (renderLangError source err <> "\n") (Done failureStatus)
          _ -> Done ExitSuccess

initialGlobals :: Map Name V
initialGlobals = Map.fromList [(name, VBuiltin b) | (name, b) <- builtinNames]

-- | One step of the budget, when there is one.
tick :: Pos -> Eval ()
tick pos =
  gets stFuel >>= \case
    Just 0 -> failAt pos "the program ran out of steps"
    Just n -> modify (\s -> s {stFuel = Just (n - 1)})
    Nothing -> pure ()

exec :: Stmt -> Eval ()
exec s = case s of
  SExpr e -> tick (exprPos e) >> void (eval e)
  SAssign pos name e -> tick pos >> eval e >>= assign name
  SAssignIndex pos name i e -> do
    tick pos
    value <- eval e
    key <- eval i
    container <- lookupName pos name
    orFail pos (setIndex container key value) >>= assign name
  SIf pos test consequent alternative -> do
    tick pos
    condition <- eval test >>= orFail pos . truth "if"
    mapM_ exec (if condition then consequent else alternative)
  SWhile pos test body -> loop
    where
      loop = do
        tick pos
        condition <- eval test >>= orFail pos . truth "while"
        when condition (iteration body loop)
  SFor pos name iterable body -> do
    tick pos
    items <- eval iterable >>= orFail pos . elements
    let go remaining = case remaining of
          [] -> pure ()
          item : rest -> do
            assign name item
            iteration body (go rest)
    go items
  SDef pos name params body -> do
    tick pos
    nested <- gets stFrame
    closure <- makeClosure name (name <$ nested) params (Right body)
    assign name (VFun closure)
  SReturn pos e -> do
    tick pos
    value <- maybe (pure VNone) evalTail e
    signal (Returned value)
  SPass -> pure ()
  SBreak _ -> signal Broke
  SContinue _ -> signal Continued
  SFixity {} -> pure ()

-- | The body of a loop, then the rest of the loop unless it breaks.
iteration :: [Stmt] -> Eval () -> Eval ()
iteration body next =
  catching (mapM_ exec body) >>= \case
    Right () -> next
    Left Continued -> next
    Left Broke -> pure ()
    Left other -> signal other

assign :: Name -> V -> Eval ()
assign name value = modify $ \s -> case stFrame s of
  Just frame -> s {stFrame = Just frame {frameLocals = Map.insert name (Just value) (frameLocals frame)}}
  Nothing -> s {stGlobals = Map.insert name value (stGlobals s)}

lookupName :: Pos -> Name -> Eval V
lookupName pos name = do
  frame <- gets stFrame
  case frame of
    Just f
      | Just slot <- Map.lookup name (frameLocals f) -> maybe (failAt pos ("local variable '" <> name <> "' referenced before assignment")) pure slot
      | Just slot <- Map.lookup name (frameCaptured f) -> maybe (failAt pos ("free variable '" <> name <> "' referenced before assignment in enclosing scope")) pure slot
    _ -> gets (Map.lookup name . stGlobals) >>= maybe (failAt pos ("name '" <> name <> "' is not defined")) pure

-- | A function value: it captures the variables around it now, by value.
makeClosure :: Name -> Maybe Name -> [Name] -> Either Expr [Stmt] -> Eval Closure
makeClosure name self params body = do
  frame <- gets stFrame
  let captured = maybe Map.empty (\f -> Map.union (frameLocals f) (frameCaptured f)) frame
      locals = either (const params) (localNames params) body
  pure (Closure name self params body locals captured)

eval :: Expr -> Eval V
eval e = case e of
  ELit _ literal -> pure (literalValue literal)
  EVar pos name -> lookupName pos name
  EList _ items -> VList . Seq.fromList <$> traverse eval items
  ECall pos callee args -> do
    f <- eval callee
    values <- traverse eval args
    call pos False f values
  EIndex pos base i -> do
    container <- eval base
    key <- eval i
    orFail pos (index container key)
  ESlice pos base lower upper -> do
    container <- eval base
    lo <- traverse eval lower
    hi <- traverse eval upper
    orFail pos (slice container lo hi)
  EUnary pos op operand -> eval operand >>= orFail pos . unary op
  EBinary pos op lhs rhs -> do
    a <- eval lhs
    b <- eval rhs
    orFail pos (binary op a b)
  EAnd pos lhs rhs -> logical pos "and" False lhs rhs
  EOr pos lhs rhs -> logical pos "or" True lhs rhs
  ECond pos test consequent alternative -> do
    condition <- eval test >>= orFail pos . truth "if"
    eval (if condition then consequent else alternative)
  ELambda _ params body -> VFun <$> makeClosure "<lambda>" Nothing params (Left body)
  where
    -- @and@ stops at False, @or@ at True; both operands must be bools.
    logical pos name stopAt lhs rhs = do
      a <- eval lhs >>= orFail pos . truth name
      if a == stopAt
        then pure (VBool a)
        else VBool <$> (eval rhs >>= orFail pos . truth name)

-- | An expression whose value the function returns: a call there replaces the caller.
evalTail :: Expr -> Eval V
evalTail e = case e of
  ECall pos callee args -> do
    f <- eval callee
    values <- traverse eval args
    call pos True f values
  _ -> eval e

literalValue :: Literal -> V
literalValue literal = case literal of
  LInt n -> VInt n
  LFloat d -> VFloat d
  LStr s -> VStr s
  LBool b -> VBool b
  LNone -> VNone

call :: Pos -> Bool -> V -> [V] -> Eval V
call pos isTail callee args = case callee of
  VBuiltin builtin -> do
    tick pos
    let arity = builtinArity builtin
    if accepts arity
      then do
        input <- gets stInput
        (value, printed, rest) <- orFail pos (callBuiltin closureName builtin args input)
        modify (\s -> s {stInput = rest, stOutput = if null printed then stOutput s else printed : stOutput s})
        pure value
      else failAt pos (arityMessage (builtinName builtin) arity (length args))
  VFun closure -> do
    tick pos
    let count = length (closureParams closure)
    if count /= length args
      then failAt pos (arityMessage (closureName closure) (count, Just count) (length args))
      else do
        depth <- gets stDepth
        let depth' = if isTail then depth else depth + 1
        if depth' > maxCallDepth
          then failAt pos ("maximum recursion depth exceeded (" <> show maxCallDepth <> " calls)")
          else enter depth' closure
  _ -> failAt pos (typeName callee <> " is not callable")
  where
    accepts (least, most) = length args >= least && maybe True (length args <=) most
    enter depth' closure = do
      saved <- gets (\s -> (stFrame s, stDepth s))
      let locals = Map.fromList [(name, Nothing) | name <- closureLocals closure]
          bound = foldr (\(name, value) -> Map.insert name (Just value)) locals (zip (closureParams closure) args)
          captured = maybe id (\self -> Map.insert self (Just (VFun closure))) (closureSelf closure) (closureCaptured closure)
      modify (\s -> s {stFrame = Just (Frame bound captured), stDepth = depth'})
      result <- catching $ case closureBody closure of
        Left body -> evalTail body
        Right body -> VNone <$ mapM_ exec body
      modify (\s -> s {stFrame = fst saved, stDepth = snd saved})
      case result of
        Right value -> pure value
        Left (Returned value) -> pure value
        Left other -> signal other
