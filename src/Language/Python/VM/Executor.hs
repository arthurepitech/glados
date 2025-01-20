module Language.Python.VM.Executor
    ( executeVM
    ) where

import qualified Data.Map as Map
import Control.Monad.State
import Language.Python.Types
import Language.Python.VM.Types

executeVM :: [VMInstruction] -> VMState -> IO PyValue
executeVM instructions initialState = do
    finalState <- execStateT (runVM instructions) initialState
    case stack finalState of
        (top:_) -> return top
        [] -> return PyNone

runVM :: [VMInstruction] -> StateT VMState IO ()
runVM instructions = do
    pc <- gets programCounter
    when (pc < length instructions) $ do
        executeInstruction (instructions !! pc)
        modify $ \s -> s { programCounter = pc + 1 }
        runVM instructions

executeInstruction :: VMInstruction -> StateT VMState IO ()
executeInstruction instr = case instr of
    LOAD_CONST val -> 
        modify $ \s -> s { stack = val : stack s }
    
    LOAD_VAR name -> do
        vars <- gets variables
        case Map.lookup name vars of
            Just val -> modify $ \s -> s { stack = val : stack s }
            Nothing -> error $ "Variable not found: " ++ name
    
    STORE_VAR name -> do
        st <- gets stack
        case st of
            (val:rest) -> modify $ \s -> s { stack = rest
                                         , variables = Map.insert name val (variables s) }
            [] -> error "Stack underflow"

    _ -> error $ "Unknown instruction: " ++ show instr 