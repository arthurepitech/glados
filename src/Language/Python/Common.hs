module Language.Python.Common
    ( compile
    ) where

import Language.Python.Types
import Language.Python.VM.Types
import qualified Data.Map as Map

-- | Compile une expression Python en instructions pour la machine virtuelle
compile :: PyExpr -> [VMInstruction]
compile expr = case expr of
    -- Charge une valeur littérale sur la pile
    PyLit val@(PyList _) -> [LOAD_CONST val]
    PyLit val -> [LOAD_CONST val]
    
    -- Charge une variable sur la pile
    PyVar name -> [LOAD_VAR name]
    
    -- Compile une assignation de variable
    PyAssign name value -> case value of
        PyFuncCall {} -> 
            compile value ++ [STORE_VAR name]
        _ -> 
            compile value ++ [STORE_VAR name]
    
    -- Compile les opérations binaires avec optimisations pour les cas simples
    PyBinOp op left right -> case (op, left, right) of
        -- Optimise la concaténation de chaînes littérales
        ("+", PyLit (PyString s1), PyLit (PyString s2)) ->
            [LOAD_CONST (PyString $ s1 ++ s2)]
        ("*", PyLit (PyString s), PyLit (PyInt n)) ->
            [LOAD_CONST (PyString $ concat $ replicate (fromInteger n) s)]
            
        -- Optimise les opérations sur les listes littérales
        ("*", PyLit (PyList l), PyLit (PyInt n)) ->
            [LOAD_CONST (PyList $ concat $ replicate (fromInteger n) l)]
        ("+", PyLit (PyList l1), PyLit (PyList l2)) ->
            [LOAD_CONST (PyList $ l1 ++ l2)]
            
        -- Optimise les opérations arithmétiques sur les littéraux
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
            
        -- Optimise les comparaisons sur les littéraux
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
        
        -- Compile l'opération binaire générique
        _ -> compile left ++ compile right ++ [BINARY_OP op]
    
    -- Compile les opérations unaires avec optimisations pour les littéraux
    PyUnaryOp op e -> case (op, e) of
        ("-", PyLit (PyInt n)) -> [LOAD_CONST (PyInt (-n))]
        ("-", PyLit (PyFloat f)) -> [LOAD_CONST (PyFloat (-f))]
        _ -> compile e ++ [UNARY_OP op]
    
    -- Compile une structure conditionnelle if-then-else
    PyIf cond thenExpr elseExpr -> 
        let thenCode = compile thenExpr
            elseCode = compile elseExpr
            condCode = compile cond
        in condCode 
           ++ [JUMP_IF_FALSE (length thenCode + 1)] 
           ++ thenCode 
           ++ [JUMP (length elseCode)] 
           ++ elseCode
    
    -- Compile un bloc d'expressions
    PyBlock exprs -> concatMap compile exprs
    
    -- Compile une définition de fonction
    PyFuncDef name params body -> 
        let compiledBody = compile body
            code = if not (any isReturnInstruction compiledBody)
                   then compiledBody ++ [LOAD_CONST PyNone, RETURN]
                   else compiledBody
            func = PyFunction params body Map.empty
        in [LOAD_CONST func, STORE_VAR name]
      where
        isReturnInstruction RETURN = True
        isReturnInstruction _ = False
    
    -- Compile un appel de fonction
    PyFuncCall name args -> 
        concatMap compile args ++ [CALL name (length args)]
    
    -- Compile une instruction return
    PyReturn e -> compile e ++ [RETURN]
    
    -- Compile une opération de puissance avec optimisations pour les littéraux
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
    
    -- Compile une f-string en concaténant ses parties
    PyFString _ parts -> 
        let compiledParts = concatMap compile parts
        in compiledParts ++ replicate (length parts - 1) (BINARY_OP "+")
    
    -- Expression non supportée
    _ -> error $ "Not implemented: " ++ show expr
optimizeExpr :: PyExpr -> PyExpr
optimizeExpr expr = case expr of
    PyBinOp "+" (PyLit (PyString s1)) (PyLit (PyString s2)) ->
        PyLit (PyString $ s1 ++ s2)
    PyBinOp op e1 e2 ->
        let e1' = optimizeExpr e1
            e2' = optimizeExpr e2
        in case (e1', e2') of
            (PyLit v1, PyLit v2) -> evaluateConstantOp op v1 v2
            _ -> PyBinOp op e1' e2'
    _ -> expr

evaluateConstantOp :: String -> PyValue -> PyValue -> PyExpr
evaluateConstantOp op v1 v2 = case (op, v1, v2) of
    ("+", PyString s1, PyString s2) -> PyLit $ PyString $ s1 ++ s2
    ("+", PyInt n1, PyInt n2) -> PyLit $ PyInt $ n1 + n2
    ("*", PyInt n1, PyInt n2) -> PyLit $ PyInt $ n1 * n2
    ("/", PyInt n1, PyInt n2) -> 
        if n2 == 0 
        then error "Division by zero"
        else PyLit $ PyFloat $ fromIntegral n1 / fromIntegral n2
    ("-", PyInt n1, PyInt n2) -> PyLit $ PyInt $ n1 - n2
    ("**", PyInt n1, PyInt n2) -> PyLit $ PyInt $ n1 ^ n2
    ("==", v1', v2') -> PyLit $ PyBool $ v1' == v2'
    ("!=", v1', v2') -> PyLit $ PyBool $ v1' /= v2'
    ("<", PyInt n1, PyInt n2) -> PyLit $ PyBool $ n1 < n2
    (">", PyInt n1, PyInt n2) -> PyLit $ PyBool $ n1 > n2
    ("<=", PyInt n1, PyInt n2) -> PyLit $ PyBool $ n1 <= n2
    (">=", PyInt n1, PyInt n2) -> PyLit $ PyBool $ n1 >= n2
    _ -> error $ "Unsupported constant operation: " ++ op ++ " on " ++ show v1 ++ " and " ++ show v2
