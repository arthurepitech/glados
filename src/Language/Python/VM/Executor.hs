{-# LANGUAGE LambdaCase #-}
module Language.Python.VM.Executor
    ( executeVM
    ) where

import qualified Data.Map as Map
import Data.List (intersperse)
import Control.Monad.State
import Control.Monad.Except
import Control.Monad.Reader
import Language.Python.Types
import Language.Python.VM.Types
import Language.Python.Common (compile)
import Language.Python.Evaluator (eval)

executeVM :: [VMInstruction] -> IO (Either String [PyValue])
executeVM instructions = runExceptT $ do
    liftIO $ putStrLn "=== Starting VM execution ==="
    let initialState = VMState 
            { globalEnv = Map.fromList [("print", PyPrimFunc "print")]
            , frames = [initFrame]
            , currentPC = 0
            , output = []
            }
    (_, finalState) <- runStateT (runVM instructions) initialState
    liftIO $ putStrLn "=== VM execution finished ==="
    -- Affiche la sortie en ordre inverse (car on accumule en haut de liste):
    liftIO $ mapM_ putStr (reverse $ output finalState)
    case frames finalState of
        (topFrame:_) -> return []
        [] -> throwError "No frames available"
  where
    initFrame = Frame Map.empty [] 0 Nothing

runVM :: [VMInstruction] -> StateT VMState (ExceptT String IO) ()
runVM instructions = do
    pc <- gets currentPC
    when (pc < length instructions) $ do
        let instr = instructions !! pc
        result <- executeInstruction instr
        case result of
            Continue -> do
                modify $ \s -> s { currentPC = pc + 1 }
                runVM instructions
            Return val -> do
                liftIO $ putStrLn $ "Function returning value: " ++ show val
                pushValue val
            Jump addr -> do
                modify $ \s -> s { currentPC = addr }
                runVM instructions
            Print str -> do
                modify $ \s -> s { output = str : output s
                                , currentPC = pc + 1 }
                runVM instructions
            Error msg -> throwError msg

executeInstruction :: VMInstruction -> StateT VMState (ExceptT String IO) VMResult
executeInstruction instr = case instr of
    LOAD_CONST val -> do
        pushValue val
        return Continue
    
    LOAD_VAR name -> do
        frame <- getCurrentFrame
        globals <- gets globalEnv
        case Map.lookup name (frameLocals frame) `mplus` Map.lookup name globals of
            Just val -> do
                pushValue val
                return Continue
            Nothing -> return $ Error $ "Variable not found: " ++ name
    
    STORE_VAR name -> do
        val <- popValue
        frame <- getCurrentFrame
        let actualValue = case val of
                PyReturnValue v -> v
                _ -> val
        let newFrame = frame { frameLocals = Map.insert name actualValue (frameLocals frame) }
        -- On peut vouloir soit stocker dans la frame locale, soit dans l'env global.
        -- Selon votre logique, vous pourriez choisir un des deux. Ici on stocke dans les deux.
        modify $ \s -> s { frames = newFrame : tail (frames s)
                         , globalEnv = Map.insert name actualValue (globalEnv s)
                         }
        return Continue
    
    BINARY_OP op -> do
        right <- popValue
        left <- popValue
        case (op, left, right) of
            ("+", PyInt n1, PyInt n2) -> do
                pushValue $ PyInt (n1 + n2)
                return Continue
            ("+", PyFloat f1, PyFloat f2) -> do
                pushValue $ PyFloat (f1 + f2)
                return Continue
            ("+", PyInt n1, PyFloat f2) -> do
                pushValue $ PyFloat (fromIntegral n1 + f2)
                return Continue
            ("+", PyFloat f1, PyInt n2) -> do
                pushValue $ PyFloat (f1 + fromIntegral n2)
                return Continue
            ("+", PyString s1, PyString s2) -> do
                pushValue $ PyString (s1 ++ s2)
                return Continue
            ("+", PyList l1, PyList l2) -> do
                pushValue $ PyList (l1 ++ l2)
                return Continue
            
            ("-", PyInt n1, PyInt n2) -> do
                pushValue $ PyInt (n1 - n2)
                return Continue
            ("-", PyFloat f1, PyFloat f2) -> do
                pushValue $ PyFloat (f1 - f2)
                return Continue
            ("-", PyInt n1, PyFloat f2) -> do
                pushValue $ PyFloat (fromIntegral n1 - f2)
                return Continue
            ("-", PyFloat f1, PyInt n2) -> do
                pushValue $ PyFloat (f1 - fromIntegral n2)
                return Continue
            
            ("*", PyInt n1, PyInt n2) -> do
                pushValue $ PyInt (n1 * n2)
                return Continue
            ("*", PyFloat f1, PyFloat f2) -> do
                pushValue $ PyFloat (f1 * f2)
                return Continue
            ("*", PyInt n1, PyFloat f2) -> do
                pushValue $ PyFloat (fromIntegral n1 * f2)
                return Continue
            ("*", PyFloat f1, PyInt n2) -> do
                pushValue $ PyFloat (f1 * fromIntegral n2)
                return Continue
            ("*", PyString s, PyInt n) -> do
                pushValue $ PyString (concat $ replicate (fromInteger n) s)
                return Continue
            ("*", PyList l, PyInt n) -> do
                pushValue $ PyList (concat $ replicate (fromInteger n) l)
                return Continue
            
            ("/", _, PyInt 0) -> return $ Error "Division by zero"
            ("/", _, PyFloat 0.0) -> return $ Error "Division by zero"
            ("/", PyInt n1, PyInt n2) -> do
                pushValue $ PyFloat (fromIntegral n1 / fromIntegral n2)
                return Continue
            ("/", PyFloat f1, PyFloat f2) -> do
                pushValue $ PyFloat (f1 / f2)
                return Continue
            ("/", PyInt n1, PyFloat f2) -> do
                pushValue $ PyFloat (fromIntegral n1 / f2)
                return Continue
            ("/", PyFloat f1, PyInt n2) -> do
                pushValue $ PyFloat (f1 / fromIntegral n2)
                return Continue
            
            ("**", PyInt n1, PyInt n2) -> do
                pushValue $ PyInt (n1 ^ n2)
                return Continue
            ("**", PyFloat f1, PyInt n2) -> do
                pushValue $ PyFloat (f1 ^^ n2)
                return Continue
            ("**", PyInt n1, PyFloat f2) -> do
                pushValue $ PyFloat (fromIntegral n1 ** f2)
                return Continue
            ("**", PyFloat f1, PyFloat f2) -> do
                pushValue $ PyFloat (f1 ** f2)
                return Continue
            
            _ -> return $ Error $ "Invalid operation: " ++ op ++ " on " ++ show left ++ " and " ++ show right
    
    UNARY_OP op -> do
        val <- popValue
        case (op, val) of
            ("-", PyInt n) -> do
                pushValue $ PyInt (-n)
                return Continue
            ("-", PyFloat f) -> do
                pushValue $ PyFloat (-f)
                return Continue
            _ -> return $ Error $ "Invalid unary operation: " ++ op ++ " on " ++ show val
    
    CALL name nargs -> do
        -- On dépile les arguments dans l'ordre (dernier argument poussé = sommet de pile)
        args <- replicateM nargs popValue
        -- On renverse pour que args[0] soit le premier saisi par l'utilisateur
        let realArgs = reverse args
        frame <- getCurrentFrame
        globals <- gets globalEnv
        
        case name of
            "print" -> do
                let printStr = formatPrintOutput realArgs
                modify $ \s -> s { output = (printStr ++ "\n") : output s }
                pushValue PyNone
                return Continue
            _ -> do
                case Map.lookup name (frameLocals frame) `mplus` Map.lookup name globals of
                    Just (PyFunction params body closure) -> do
                        -- Vérifie la bonne arité
                        when (length params /= length realArgs) $
                            throwError $ "Function '" ++ name ++ "' expects " 
                                      ++ show (length params) ++ " arguments, but got " 
                                      ++ show (length realArgs)
                        let newFrame = Frame 
                                { frameLocals = foldr (\(p,v) acc -> Map.insert p v acc) 
                                                     closure 
                                                     (zip params realArgs)
                                , frameValues = []
                                , frameReturn = 0
                                , frameParent = Just frame
                                }
                        
                        pushFrame newFrame
                        let instructions = compile body
                        execResult <- executeInstructions instructions
                        
                        returnValue <- case execResult of
                            Return val -> return val
                            _ -> case frameValues newFrame of
                                (v:_) -> return v
                                [] -> return PyNone
                        
                        _ <- popFrame
                        pushValue returnValue
                        return Continue
                        
                    _ -> throwError $ "Function not found: " ++ name
    
    RETURN -> do
        val <- popValue
        return $ Return val
    
    JUMP addr -> return $ Jump addr

    JUMP_IF_FALSE offset -> do
        cond <- popValue
        case cond of
            PyBool False -> return $ Jump offset
            _ -> return Continue

    MAKE_LIST n -> do
        items <- replicateM n popValue
        pushValue $ PyList (reverse items)
        return Continue

    POP -> do
        _ <- popValue
        return Continue

    MAKE_FUNCTION -> return $ Error "Instruction MAKE_FUNCTION not yet implemented"

getCurrentFrame :: StateT VMState (ExceptT String IO) Frame
getCurrentFrame = do
    fs <- gets frames
    case fs of
        (f:_) -> return f
        [] -> throwError "No current frame"

pushFrame :: Frame -> StateT VMState (ExceptT String IO) ()
pushFrame frame = modify $ \s -> s { frames = frame : frames s }

popFrame :: StateT VMState (ExceptT String IO) Frame
popFrame = do
    fs <- gets frames
    case fs of
        (f:rest) -> do
            modify $ \s -> s { frames = rest }
            return f
        [] -> throwError "No frame to pop"

pushValue :: PyValue -> StateT VMState (ExceptT String IO) ()
pushValue val = do
    frame <- getCurrentFrame
    let newFrame = frame { frameValues = val : frameValues frame }
    modify $ \s -> s { frames = newFrame : tail (frames s) }

popValue :: StateT VMState (ExceptT String IO) PyValue
popValue = do
    frame <- getCurrentFrame
    case frameValues frame of
        (v:vs) -> do
            let newFrame = frame { frameValues = vs }
            modify $ \s -> s { frames = newFrame : tail (frames s) }
            return v
        [] -> do
            liftIO $ putStrLn "Stack underflow detected!"
            throwError "Stack underflow"

lookupVariable :: String -> StateT VMState (ExceptT String IO) PyValue
lookupVariable name = do
    frame <- getCurrentFrame
    case Map.lookup name (frameLocals frame) of
        Just val -> return val
        Nothing -> do
            globals <- gets globalEnv
            case Map.lookup name globals of
                Just val -> return val
                Nothing -> throwError $ "Variable not found: " ++ name

storeVariable :: String -> PyValue -> StateT VMState (ExceptT String IO) ()
storeVariable name val = do
    frame <- getCurrentFrame
    let newFrame = frame { frameLocals = Map.insert name val (frameLocals frame) }
    modify $ \s -> s { frames = newFrame : tail (frames s) }

--------------------------------------------------------------------------------
-- NOUVELLE VERSION de formatPrintOutput, sans guillemets superflus :
--------------------------------------------------------------------------------

formatPrintOutput :: [PyValue] -> String
formatPrintOutput [] = ""
formatPrintOutput (x:xs) =
    let sep = if null xs then "" else " "
    in case x of
         PyReturnValue v -> showValue v ++ sep ++ formatPrintOutput xs
         PyNone          -> showValue PyNone ++ sep ++ formatPrintOutput xs
         _               -> showValue x ++ sep ++ formatPrintOutput xs

showValue :: PyValue -> String
showValue (PyInt n)       = show n                 -- "42"
showValue (PyFloat f)     = show f                 -- "3.14"
showValue (PyString s)    = s                      -- "hello"
showValue (PyBool True)   = "True"
showValue (PyBool False)  = "False"
showValue (PyList vs)     =
    "[" ++ unwords (map showValue vs) ++ "]"
showValue (PyDict d)      =
    "{" ++ unwords [ k ++ ":" ++ showValue v | (k,v) <- Map.toList d ] ++ "}"
showValue PyNone          = "None"
showValue (PyFunction p _ _)  = "<function " ++ unwords p ++ ">"
showValue (PyPrimFunc nm)     = "<primitive " ++ nm ++ ">"
showValue (PyReturnValue val) = showValue val

--------------------------------------------------------------------------------

executeInstructions :: [VMInstruction] -> StateT VMState (ExceptT String IO) VMResult
executeInstructions instructions = do
    -- On parcourt la liste, mais on s'arrête si on obtient Return ou Error
    -- ce qui simule un "bloc" de code
    forM_ instructions $ \instr -> do
        result <- executeInstruction instr
        case result of
            Return val -> return (Return val)
            Error msg  -> throwError msg
            _          -> return Continue
    return Continue