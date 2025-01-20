module Language.Python.Common
    ( compile
    ) where

import Language.Python.Types
import Language.Python.VM.Types
import qualified Data.Map as Map

compile :: PyExpr -> [VMInstruction]
compile expr = case expr of
    -- Valeurs littérales
    PyLit val@(PyList _) -> [LOAD_CONST val]
    PyLit val -> [LOAD_CONST val]
    
    -- Variables
    PyVar name -> [LOAD_VAR name]
    
    -- Assignation
    PyAssign name value -> case value of
        PyFuncCall {} -> 
            compile value ++  -- Compile l'appel de fonction
            [STORE_VAR name]  -- Stocke le résultat dans la variable
        _ -> 
            compile value ++ 
            [STORE_VAR name]
    
    -- Opérations binaires avec optimisations
    PyBinOp op left right -> case (op, left, right) of
        -- Optimisations pour les chaînes
        ("+", PyLit (PyString s1), PyLit (PyString s2)) ->
            [LOAD_CONST (PyString $ s1 ++ s2)]
        ("*", PyLit (PyString s), PyLit (PyInt n)) ->
            [LOAD_CONST (PyString $ concat $ replicate (fromInteger n) s)]
            
        -- Optimisations pour les listes
        ("*", PyLit (PyList l), PyLit (PyInt n)) ->
            [LOAD_CONST (PyList $ concat $ replicate (fromInteger n) l)]
        ("+", PyLit (PyList l1), PyLit (PyList l2)) ->
            [LOAD_CONST (PyList $ l1 ++ l2)]
            
        -- Optimisations arithmétiques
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
            
        -- Optimisations pour les comparaisons
        ("==", PyLit v1, PyLit v2) ->
            [LOAD_CONST (PyBool $ v1 == v2)]
        ("!=", PyLit v1, PyLit v2) ->
            [LOAD_CONST (PyBool $ v1 /= v2)]
        ("<",  PyLit (PyInt n1),  PyLit (PyInt n2)) ->
            [LOAD_CONST (PyBool $ n1 < n2)]
        (">",  PyLit (PyInt n1),  PyLit (PyInt n2)) ->
            [LOAD_CONST (PyBool $ n1 > n2)]
        ("<=", PyLit (PyInt n1),  PyLit (PyInt n2)) ->
            [LOAD_CONST (PyBool $ n1 <= n2)]
        (">=", PyLit (PyInt n1),  PyLit (PyInt n2)) ->
            [LOAD_CONST (PyBool $ n1 >= n2)]
        
        -- Cas général
        _ -> compile left ++ compile right ++ [BINARY_OP op]
    
    -- Opérations unaires
    PyUnaryOp op e -> case (op, e) of
        ("-", PyLit (PyInt n)) -> [LOAD_CONST (PyInt (-n))]
        ("-", PyLit (PyFloat f)) -> [LOAD_CONST (PyFloat (-f))]
        _ -> compile e ++ [UNARY_OP op]
    
    -- Structures de contrôle
    PyIf cond thenExpr elseExpr -> 
        let thenCode = compile thenExpr
            elseCode = compile elseExpr
            condCode = compile cond
        in condCode 
           ++ [JUMP_IF_FALSE (length thenCode + 1)] 
           ++ thenCode 
           ++ [JUMP (length elseCode)] 
           ++ elseCode
    
    PyBlock exprs -> concatMap compile exprs
    
    -- Fonctions
    PyFuncDef name params body -> 
        let compiledBody = compile body
            code = if not (any isReturnInstruction compiledBody)
                   then compiledBody ++ [LOAD_CONST PyNone, RETURN]
                   else compiledBody
            func = PyFunction params body Map.empty
        in [LOAD_CONST func, STORE_VAR name]
      where
        -- Détecte s'il y a au moins un RETURN dans la liste d'instructions compilées
        isReturnInstruction RETURN = True
        isReturnInstruction _ = False
    
    -- Appels de fonction
    PyFuncCall name args -> 
        -- Compilation dans l'ordre NORMAL (pas de reverse ici)
        concatMap compile args ++ 
        [CALL name (length args)]
    
    -- Return
    PyReturn e -> compile e ++ [RETURN]
    
    -- Puissance
    PyPower base exp -> case (base, exp) of
        (PyLit (PyInt b), PyLit (PyInt e)) ->
            [LOAD_CONST (PyInt $ b ^ e)]
        (PyLit (PyFloat b), PyLit (PyInt e)) ->
            [LOAD_CONST (PyFloat $ b ^^ e)]
        (PyLit (PyInt b), PyLit (PyFloat e)) ->
            [LOAD_CONST (PyFloat $ fromIntegral b ** e)]
        (PyLit (PyFloat b), PyLit (PyFloat e)) ->
            [LOAD_CONST (PyFloat $ b ** e)]
        _ -> compile base ++ compile exp ++ [BINARY_OP "**"]
    
    -- F-strings
    PyFString _ parts -> 
        let compiledParts = concatMap compile parts
        in compiledParts ++ replicate (length parts - 1) (BINARY_OP "+")
    
    -- Non implémenté
    _ -> error $ "Not implemented: " ++ show expr