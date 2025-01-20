module Language.Python.Compiler
    ( compile
    , compilePython
    , serialize
    , deserialize
    ) where

import Language.Python.Types
import Language.Python.VM.Types (VMInstruction(..))
import Language.Python.Parser (parsePython)
import qualified Data.ByteString.Lazy as BS
import Data.Binary (encode, decode)
import qualified Data.Map as Map

-- Fonction pour compiler une chaîne Python
compilePython :: String -> Either String [VMInstruction]
compilePython input = case parsePython input of
    Left err -> Left $ show err
    Right exprs -> Right $ concatMap compile exprs

-- Sérialisation des instructions VM
serialize :: [VMInstruction] -> BS.ByteString
serialize = encode

-- Désérialisation des instructions VM
deserialize :: BS.ByteString -> Either String [VMInstruction]
deserialize bs = Right $ decode bs

compile :: PyExpr -> [VMInstruction]
compile expr = case expr of
    PyLit val@(PyList _) -> [LOAD_CONST val]
    PyLit val -> [LOAD_CONST val]
    
    PyVar name -> [LOAD_VAR name]
    
    PyAssign name value -> compile value ++ [STORE_VAR name]
    
    PyBinOp op left right -> case (op, left, right) of
        -- Optimisations pour les chaînes littérales
        ("+", PyLit (PyString s1), PyLit (PyString s2)) ->
            [LOAD_CONST (PyString $ s1 ++ s2)]
        ("*", PyLit (PyString s), PyLit (PyInt n)) ->
            [LOAD_CONST (PyString $ concat $ replicate (fromInteger n) s)]
        
        -- Optimisations pour les listes littérales
        ("*", PyLit (PyList l), PyLit (PyInt n)) ->
            [LOAD_CONST (PyList $ concat $ replicate (fromInteger n) l)]
        ("+", PyLit (PyList l1), PyLit (PyList l2)) ->
            [LOAD_CONST (PyList $ l1 ++ l2)]
            
        -- Opérateurs arithmétiques
        ("+", PyLit (PyInt n1), PyLit (PyInt n2)) ->
            [LOAD_CONST (PyInt $ n1 + n2)]
        ("+", PyLit (PyFloat f1), PyLit (PyFloat f2)) ->
            [LOAD_CONST (PyFloat $ f1 + f2)]
        ("-", PyLit (PyInt n1), PyLit (PyInt n2)) ->
            [LOAD_CONST (PyInt $ n1 - n2)]
        ("-", PyLit (PyFloat f1), PyLit (PyFloat f2)) ->
            [LOAD_CONST (PyFloat $ f1 - f2)]
        ("*", PyLit (PyInt n1), PyLit (PyInt n2)) ->
            [LOAD_CONST (PyInt $ n1 * n2)]
        ("*", PyLit (PyFloat f1), PyLit (PyFloat f2)) ->
            [LOAD_CONST (PyFloat $ f1 * f2)]
        ("/", PyLit (PyInt n1), PyLit (PyInt n2)) ->
            [LOAD_CONST (PyFloat $ fromIntegral n1 / fromIntegral n2)]
        ("/", PyLit (PyFloat f1), PyLit (PyFloat f2)) ->
            [LOAD_CONST (PyFloat $ f1 / f2)]
            
        -- Opérateurs de comparaison
        ("==", PyLit v1, PyLit v2) ->
            [LOAD_CONST (PyBool $ v1 == v2)]
        ("!=", PyLit v1, PyLit v2) ->
            [LOAD_CONST (PyBool $ v1 /= v2)]
        ("<", PyLit (PyInt n1), PyLit (PyInt n2)) ->
            [LOAD_CONST (PyBool $ n1 < n2)]
        (">", PyLit (PyInt n1), PyLit (PyInt n2)) ->
            [LOAD_CONST (PyBool $ n1 > n2)]
        ("<=", PyLit (PyInt n1), PyLit (PyInt n2)) ->
            [LOAD_CONST (PyBool $ n1 <= n2)]
        (">=", PyLit (PyInt n1), PyLit (PyInt n2)) ->
            [LOAD_CONST (PyBool $ n1 >= n2)]
            
        -- Cas général pour les expressions non-littérales
        _ -> compile left ++ compile right ++ [BINARY_OP op]
    
    PyUnaryOp op e -> case (op, e) of
        ("-", PyLit (PyInt n)) -> [LOAD_CONST (PyInt (-n))]
        ("-", PyLit (PyFloat f)) -> [LOAD_CONST (PyFloat (-f))]
        _ -> compile e ++ [UNARY_OP op]
    
    PyIf cond thenExpr elseExpr -> 
        let thenCode = compile thenExpr
            elseCode = compile elseExpr
            condCode = compile cond
        in condCode ++ [JUMP_IF_FALSE (length thenCode + 1)] 
           ++ thenCode ++ [JUMP (length elseCode)] ++ elseCode
    
    PyBlock exprs -> concatMap compile exprs
    
    PyFuncDef name p b ->
        let compiledBody = compile b
            code = if null compiledBody || last compiledBody /= RETURN
                  then compiledBody ++ [LOAD_CONST PyNone, RETURN]
                  else compiledBody
            func = PyFunction p b Map.empty
        in [LOAD_CONST func, STORE_VAR name] ++ code
    
    PyFuncCall "list" args ->
        concatMap compile args ++ [MAKE_LIST (length args)]
    PyFuncCall name args -> 
        let argCode = concatMap compile (reverse args)
        in argCode ++ [CALL name (length args)]
    
    PyReturn e -> compile e ++ [RETURN]
    
    PyPower base exponent -> case (base, exponent) of
        (PyLit (PyInt b), PyLit (PyInt e)) ->
            [LOAD_CONST (PyInt $ b ^ e)]
        (PyLit (PyFloat b), PyLit (PyInt e)) ->
            [LOAD_CONST (PyFloat $ b ^^ e)]
        (PyLit (PyInt b), PyLit (PyFloat e)) ->
            [LOAD_CONST (PyFloat $ fromIntegral b ** e)]
        (PyLit (PyFloat b), PyLit (PyFloat e)) ->
            [LOAD_CONST (PyFloat $ b ** e)]
        _ -> compile base ++ compile exponent ++ [BINARY_OP "**"]
    
    PyFString template parts ->
        let compiledParts = concatMap compile parts
        in compiledParts ++ [BINARY_OP "+"]
    
    _ -> error $ "Not implemented: " ++ show expr 