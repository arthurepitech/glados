module Language.Python.VM.Executor
    ( executeVM
    ) where

import qualified Data.Map as Map
import Control.Monad.State
import Control.Monad.Except
import Control.Monad.Reader
import Language.Python.Types
import Language.Python.VM.Types
import Language.Python.Evaluator (eval)

executeVM :: [VMInstruction] -> IO (Either String [PyValue])
executeVM instructions = runExceptT $ do
    finalState <- execStateT (runVM instructions) initialState
    return $ reverse $ stack finalState
  where
    initialState = VMState 
        { stack = []
        , variables = Map.fromList [("print", PyPrimFunc "print")]
        , programCounter = 0
        , returnStack = []
        , frameStack = []
        }

runVM :: [VMInstruction] -> StateT VMState (ExceptT String IO) ()
runVM instructions = do
    pc <- gets programCounter
    when (pc < length instructions) $ do
        executeInstruction (instructions !! pc)
        modify $ \s -> s { programCounter = pc + 1 }
        runVM instructions

executeInstruction :: VMInstruction -> StateT VMState (ExceptT String IO) ()
executeInstruction instr = case instr of
    LOAD_CONST val -> push val
    
    LOAD_VAR name -> do
        vars <- gets variables
        case Map.lookup name vars of
            Just val -> push val
            Nothing -> throwError $ "Variable not found: " ++ name
    
    STORE_VAR name -> do
        val <- pop
        modify $ \s -> s { variables = Map.insert name val (variables s) }
    
    BINARY_OP op -> do
        right <- pop
        left <- pop
        case (op, left, right) of
            ("+", PyInt n1, PyInt n2) -> push $ PyInt (n1 + n2)
            ("+", PyFloat f1, PyFloat f2) -> push $ PyFloat (f1 + f2)
            ("+", PyString s1, PyString s2) -> push $ PyString (s1 ++ s2)
            ("+", PyList l1, PyList l2) -> push $ PyList (l1 ++ l2)
            ("*", PyInt n1, PyInt n2) -> push $ PyInt (n1 * n2)
            ("*", PyString s, PyInt n) -> push $ PyString (concat $ replicate (fromInteger n) s)
            ("*", PyList l, PyInt n) -> push $ PyList (concat $ replicate (fromInteger n) l)
            ("/", _, PyInt 0) -> throwError "Division by zero"
            ("/", PyInt n1, PyInt n2) -> push $ PyFloat (fromIntegral n1 / fromIntegral n2)
            ("/", PyFloat f1, PyFloat f2) -> push $ PyFloat (f1 / f2)
            ("**", PyInt n1, PyInt n2) -> push $ PyInt (n1 ^ n2)
            ("**", PyFloat f1, PyInt n2) -> push $ PyFloat (f1 ^^ n2)
            _ -> throwError $ "Invalid operation: " ++ op
    
    UNARY_OP "-" -> do
        val <- pop
        case val of
            PyInt n -> push $ PyInt (-n)
            PyFloat f -> push $ PyFloat (-f)
            _ -> throwError "Invalid unary operation"
    
    CALL name nargs -> do
        args <- replicateM nargs pop
        vars <- gets variables
        case Map.lookup name vars of
            Just (PyFunction params body closure) -> do
                if length params /= length args
                    then throwError $ "Wrong number of arguments for " ++ name
                    else do
                        -- Sauvegarder l'environnement actuel
                        currentEnv <- gets variables
                        modify $ \s -> s { frameStack = currentEnv : frameStack s }
                        
                        -- Créer le nouvel environnement
                        let newEnv = foldr (\(p, v) acc -> Map.insert p v acc) 
                                          closure 
                                          (zip params (reverse args))
                        
                        -- Exécuter le corps de la fonction
                        modify $ \s -> s { variables = newEnv }
                        result <- liftIO $ runExceptT $ runReaderT (eval body) newEnv
                        case result of
                            Left err -> throwError err
                            Right val -> do
                                -- Restaurer l'environnement précédent
                                oldEnv <- gets (head . frameStack)
                                modify $ \s -> s { variables = oldEnv
                                               , frameStack = tail (frameStack s)
                                               }
                                -- Gérer la valeur de retour
                                case val of
                                    PyReturnValue v -> push v
                                    _ -> push PyNone
            Just (PyPrimFunc "print") -> do
                liftIO $ mapM_ (\v -> putStr (show v ++ " ")) (reverse args)
                liftIO $ putStrLn ""
                push PyNone
            _ -> throwError $ "Function not found: " ++ name
    
    MAKE_LIST n -> do
        items <- replicateM n pop
        push $ PyList (reverse items)
    
    RETURN -> do
        val <- pop
        push (PyReturnValue val)
    
    _ -> throwError $ "Instruction not implemented: " ++ show instr

push :: PyValue -> StateT VMState (ExceptT String IO) ()
push val = modify $ \s -> s { stack = val : stack s }

pop :: StateT VMState (ExceptT String IO) PyValue
pop = do
    st <- gets stack
    case st of
        [] -> throwError "Stack underflow"
        (x:xs) -> do
            modify $ \s -> s { stack = xs }
            return x