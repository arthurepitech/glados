-- | The virtual machine of part 2: a stack machine that runs the bytecode, one instruction at
-- a time.
--
-- Each call has a frame: the function, the instruction pointer, the local slots and an operand
-- stack. A 'TailCall' replaces the frame of the caller, so recursion in tail position runs in
-- constant space. The machine is pure: it yields what the program prints as it goes ('run'),
-- or every state it goes through ('trace'), for the page that shows a program step by step.
module Glados.Vm.Machine
  ( run,
    trace,
    Snapshot (..),
    FrameView (..),
    maxFrames,
  )
where

import Data.Array (Array, bounds, listArray, (!))
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (fromMaybe)
import Data.Sequence qualified as Seq
import Glados.Bytecode.Instruction
import Glados.Common.Output (Output (..), failureStatus)
import Glados.Lang.Position (LangError (..), Pos, Stage (..), noPos, renderLangError)
import Glados.Lang.Value
import System.Exit (ExitCode (..))

-- | A function value: which function, and what its closure captured (nothing when unassigned).
data Closure = Closure
  { closureFunction :: !Int,
    closureCaptures :: ![Maybe V]
  }

type V = Value Closure

data Frame = Frame
  { frameClosure :: !Closure,
    frameIp :: !Int,
    frameLocals :: !(IntMap.IntMap V),
    frameStack :: ![V]
  }

data Machine = Machine
  { machineFrames :: ![Frame],
    machineGlobals :: !(IntMap.IntMap V),
    machineInput :: Input,
    machineDepth :: !Int
  }

-- | The program in arrays, for constant-time access.
data Loaded = Loaded
  { loadedSource :: !String,
    loadedConstants :: !(Array Int V),
    loadedNames :: !(Array Int String),
    loadedFunctions :: !(Array Int Function),
    loadedCode :: !(Array Int (Array Int Instr)),
    loadedPositions :: !(Array Int (Array Int Pos))
  }

-- | Frames that may wait at once, the same limit as the reference interpreter's.
maxFrames :: Int
maxFrames = 100000

data Step
  = Continue !Machine
  | Printed !String !Machine
  | Halted
  | Crashed !LangError

load :: Program -> Loaded
load program =
  Loaded
    { loadedSource = programSource program,
      loadedConstants = array (map constantValue (programConstants program)),
      loadedNames = array (programNames program),
      loadedFunctions = array functions,
      loadedCode = array (map (array . functionCode) functions),
      loadedPositions = array (map (array . functionPositions) functions)
    }
  where
    functions = programFunctions program
    array xs = listArray (0, length xs - 1) xs
    constantValue c = case c of
      CInt n -> VInt n
      CFloat d -> VFloat d
      CStr s -> VStr s

-- | The machine at the start: the top level running, the builtins bound to their names.
start :: Loaded -> Input -> Machine
start loaded input =
  Machine
    { machineFrames = [Frame (Closure mainFunction []) 0 IntMap.empty []],
      machineGlobals =
        IntMap.fromList
          [ (i, VBuiltin b)
          | i <- indices (loadedNames loaded),
            Just b <- [builtinByName (loadedNames loaded ! i)]
          ],
      machineInput = input,
      machineDepth = 1
    }

indices :: Array Int a -> [Int]
indices a = let (lo, hi) = bounds a in [lo .. hi]

-- | Runs a verified program on its standard input.
run :: Program -> Input -> Output
run program input = go (start loaded input)
  where
    loaded = load program
    go machine = case step loaded machine of
      Continue next -> go next
      Printed text next -> Out text (go next)
      Halted -> Done ExitSuccess
      Crashed err -> Err (renderLangError (loadedSource loaded) err <> "\n") (Done failureStatus)

-- | What the page shows of a frame.
data FrameView = FrameView
  { viewFunction :: !String,
    viewIndex :: !Int,
    viewIp :: !Int,
    viewStack :: ![String],
    viewLocals :: ![(String, Maybe String)]
  }

-- | The machine before an instruction runs: the frames (innermost first), the globals the
-- program has set, and what it has printed so far.
data Snapshot = Snapshot
  { snapshotFrames :: ![FrameView],
    snapshotInstruction :: !(Maybe Instr),
    snapshotPosition :: !Pos,
    snapshotGlobals :: ![(String, String)],
    snapshotOutput :: !String,
    snapshotError :: !(Maybe String)
  }

-- | Every state of a run, at most so many; the last one says how the run ended, if it did.
trace :: Int -> Program -> Input -> [Snapshot]
trace limit program input = go limit "" (start loaded input)
  where
    loaded = load program
    go remaining printed machine
      | remaining <= 0 = []
      | otherwise =
          snapshot loaded printed machine Nothing : case step loaded machine of
            Continue next -> go (remaining - 1) printed next
            Printed text next -> go (remaining - 1) (printed <> text) next
            Halted -> []
            Crashed err -> [(snapshot loaded printed machine (Just (renderLangError (loadedSource loaded) err))) {snapshotInstruction = Nothing}]

snapshot :: Loaded -> String -> Machine -> Maybe String -> Snapshot
snapshot loaded printed machine err =
  Snapshot
    { snapshotFrames = map view (machineFrames machine),
      snapshotInstruction = current >>= uncurry fetch,
      snapshotPosition = maybe noPos (uncurry position) current,
      snapshotGlobals =
        [ (loadedNames loaded ! i, repr nameOf v)
        | (i, v) <- IntMap.toList (machineGlobals machine),
          not (isBuiltin v)
        ],
      snapshotOutput = printed,
      snapshotError = err
    }
  where
    current = case machineFrames machine of
      frame : _ -> Just (closureFunction (frameClosure frame), frameIp frame)
      [] -> Nothing
    fetch = instructionAt loaded
    position f ip = fromMaybe noPos (lookupArray (loadedPositions loaded) f >>= (`lookupArray` ip))
    nameOf = functionNameOf loaded
    isBuiltin v = case v of
      VBuiltin _ -> True
      _ -> False
    view frame =
      let f = closureFunction (frameClosure frame)
          names = maybe [] functionLocals (lookupArray (loadedFunctions loaded) f)
       in FrameView
            { viewFunction = functionNameOf loaded (frameClosure frame),
              viewIndex = f,
              viewIp = frameIp frame,
              viewStack = map (repr nameOf) (frameStack frame),
              viewLocals = [(name, repr nameOf <$> IntMap.lookup slot (frameLocals frame)) | (slot, name) <- zip [0 ..] names]
            }

functionNameOf :: Loaded -> Closure -> String
functionNameOf loaded c = maybe "?" functionName (lookupArray (loadedFunctions loaded) (closureFunction c))

lookupArray :: Array Int a -> Int -> Maybe a
lookupArray a i = let (lo, hi) = bounds a in if i >= lo && i <= hi then Just (a ! i) else Nothing

instructionAt :: Loaded -> Int -> Int -> Maybe Instr
instructionAt loaded f ip = lookupArray (loadedCode loaded) f >>= (`lookupArray` ip)

-- | Runs the instruction at the instruction pointer of the current frame.
step :: Loaded -> Machine -> Step
step loaded machine = case machineFrames machine of
  [] -> Halted
  frame : callers -> case instructionAt loaded function ip of
    Nothing -> corrupt "the instruction pointer left the code"
    Just instr -> execute instr frame callers
    where
      function = closureFunction (frameClosure frame)
      ip = frameIp frame
  where
    pos = case machineFrames machine of
      frame : _ -> fromMaybe noPos (lookupArray (loadedPositions loaded) (closureFunction (frameClosure frame)) >>= (`lookupArray` frameIp frame))
      [] -> noPos
    failure message = Crashed (LangError RuntimeStage pos message)
    corrupt message = failure ("corrupt bytecode: " <> message)
    orFail = either failure
    nameOf = functionNameOf loaded
    -- Moves to the next instruction with the frame changed.
    next frame callers = Continue machine {machineFrames = frame {frameIp = frameIp frame + 1} : callers}
    push v frame = next frame {frameStack = v : frameStack frame}
    localName frame slot = fromMaybe "?" (lookupArray (loadedFunctions loaded) (closureFunction (frameClosure frame)) >>= \f -> lookupList (functionLocals f) slot)
    captureName frame i = fromMaybe "?" (lookupArray (loadedFunctions loaded) (closureFunction (frameClosure frame)) >>= \f -> lookupList (functionCaptures f) i)

    execute instr frame callers = case instr of
      PushConst i -> maybe (corrupt "no such constant") (\v -> push v frame callers) (lookupArray (loadedConstants loaded) i)
      PushNone -> push VNone frame callers
      PushBool b -> push (VBool b) frame callers
      LoadLocal slot -> case IntMap.lookup slot (frameLocals frame) of
        Just v -> push v frame callers
        Nothing -> failure ("local variable '" <> localName frame slot <> "' referenced before assignment")
      StoreLocal slot -> pop1 frame $ \v frame' -> next frame' {frameLocals = IntMap.insert slot v (frameLocals frame')} callers
      LoadCapture i -> case lookupList (closureCaptures (frameClosure frame)) i of
        Just (Just v) -> push v frame callers
        Just Nothing -> failure ("free variable '" <> captureName frame i <> "' referenced before assignment in enclosing scope")
        Nothing -> corrupt "no such captured value"
      LoadSelf -> push (VFun (frameClosure frame)) frame callers
      LoadGlobal n -> case IntMap.lookup n (machineGlobals machine) of
        Just v -> push v frame callers
        Nothing -> failure ("name '" <> fromMaybe "?" (lookupArray (loadedNames loaded) n) <> "' is not defined")
      StoreGlobal n -> pop1 frame $ \v frame' ->
        Continue
          machine
            { machineFrames = frame' {frameIp = frameIp frame' + 1} : callers,
              machineGlobals = IntMap.insert n v (machineGlobals machine)
            }
      MakeClosure f sources ->
        let captured = map (capture frame) sources
         in push (VFun (Closure f captured)) frame callers
      MakeList n -> popN n frame $ \values frame' -> push (VList (Seq.fromList values)) frame' callers
      Call n -> popN n frame $ \args frame' -> pop1 frame' $ \callee frame'' -> call False callee args frame'' callers
      TailCall n -> popN n frame $ \args frame' -> pop1 frame' $ \callee frame'' -> call True callee args frame'' callers
      Return -> pop1 frame $ \v _ -> returnValue v callers
      Jump target -> Continue machine {machineFrames = frame {frameIp = target} : callers}
      JumpIfFalse construct target -> branch construct False target frame callers
      JumpIfTrue construct target -> branch construct True target frame callers
      CheckBool construct -> case frameStack frame of
        v : _ -> orFail (const (next frame callers)) (truth (constructName construct) v)
        [] -> corrupt "the stack is empty"
      Unary op -> pop1 frame $ \v frame' -> orFail (\r -> push r frame' callers) (unary op v)
      Binary op -> pop1 frame $ \b frame' -> pop1 frame' $ \a frame'' -> orFail (\r -> push r frame'' callers) (binary op a b)
      Index -> pop1 frame $ \i frame' -> pop1 frame' $ \c frame'' -> orFail (\r -> push r frame'' callers) (index c i)
      Slice hasLower hasUpper ->
        popOptional hasUpper frame $ \upper frame' ->
          popOptional hasLower frame' $ \lower frame'' ->
            pop1 frame'' $ \c frame''' -> orFail (\r -> push r frame''' callers) (slice c lower upper)
      SetIndex -> pop1 frame $ \c frame' -> pop1 frame' $ \i frame'' -> pop1 frame'' $ \v frame''' -> orFail (\r -> push r frame''' callers) (setIndex c i v)
      Elements -> pop1 frame $ \v frame' -> orFail (\items -> push (VList (Seq.fromList items)) frame' callers) (elements v)
      ForNext listSlot counterSlot exit -> case (IntMap.lookup listSlot (frameLocals frame), IntMap.lookup counterSlot (frameLocals frame)) of
        (Just (VList items), Just (VInt k))
          | Just item <- Seq.lookup (fromInteger k) items ->
              push item frame {frameLocals = IntMap.insert counterSlot (VInt (k + 1)) (frameLocals frame)} callers
          | otherwise -> Continue machine {machineFrames = frame {frameIp = exit} : callers}
        _ -> corrupt "a for loop lost its list"
      Pop -> pop1 frame $ \_ frame' -> next frame' callers

    pop1 frame k = case frameStack frame of
      v : rest -> k v frame {frameStack = rest}
      [] -> corrupt "the stack is empty"
    popN n frame k
      | length (take n (frameStack frame)) < n = corrupt "the stack is too short"
      | otherwise = k (reverse (take n (frameStack frame))) frame {frameStack = drop n (frameStack frame)}
    popOptional present frame k
      | present = pop1 frame (k . Just)
      | otherwise = k Nothing frame

    capture frame source = case source of
      FromLocal slot -> IntMap.lookup slot (frameLocals frame)
      FromCapture i -> fromMaybe Nothing (lookupList (closureCaptures (frameClosure frame)) i)
      FromSelf -> Just (VFun (frameClosure frame))

    branch construct jumpWhen target frame callers = pop1 frame $ \v frame' ->
      orFail
        (\b -> if b == jumpWhen then Continue machine {machineFrames = frame' {frameIp = target} : callers} else next frame' callers)
        (truth (constructName construct) v)

    returnValue v callers = case callers of
      [] -> Halted
      caller : rest -> Continue machine {machineFrames = caller {frameStack = v : frameStack caller} : rest, machineDepth = machineDepth machine - 1}

    -- The caller's frame, its instruction pointer already past the call.
    call isTail callee args frame callers = case callee of
      VBuiltin builtin ->
        let (least, most) = builtinArity builtin
         in if length args < least || maybe False (length args >) most
              then failure (arityMessage (builtinName builtin) (least, most) (length args))
              else case callBuiltin nameOf builtin args (machineInput machine) of
                Left message -> failure message
                Right (v, printed, rest) ->
                  let machine' = machine {machineInput = rest}
                      after =
                        if isTail
                          then case callers of
                            [] -> Halted
                            caller : more -> Continue machine' {machineFrames = caller {frameStack = v : frameStack caller} : more, machineDepth = machineDepth machine - 1}
                          else Continue machine' {machineFrames = frame {frameIp = frameIp frame + 1, frameStack = v : frameStack frame} : callers}
                   in if null printed then after else printedThen printed after
      VFun c -> case lookupArray (loadedFunctions loaded) (closureFunction c) of
        Nothing -> corrupt "no such function"
        Just f
          | functionParams f /= length args ->
              failure (arityMessage (functionName f) (functionParams f, Just (functionParams f)) (length args))
          | otherwise ->
              let depth = if isTail then machineDepth machine else machineDepth machine + 1
                  callee' = Frame c 0 (IntMap.fromList (zip [0 ..] args)) []
                  frames = if isTail then callee' : callers else callee' : frame {frameIp = frameIp frame + 1} : callers
               in if depth > maxFrames
                    then failure ("maximum recursion depth exceeded (" <> show maxFrames <> " calls)")
                    else Continue machine {machineFrames = frames, machineDepth = depth}
      _ -> failure (typeName callee <> " is not callable")

    printedThen printed after = case after of
      Continue m -> Printed printed m
      Halted -> Printed printed (machine {machineFrames = []})
      other -> other

lookupList :: [a] -> Int -> Maybe a
lookupList xs i
  | i < 0 = Nothing
  | otherwise = case drop i xs of
      x : _ -> Just x
      [] -> Nothing
