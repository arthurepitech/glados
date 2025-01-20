module Language.Python.Compiler
    ( compile
    ) where

import Language.Python.Types
import Language.Python.VM.Types
import qualified Data.Map as Map

compile :: PyExpr -> [VMInstruction]
compile expr = case expr of
    PyLit val -> [LOAD_CONST val]
    PyVar name -> [LOAD_VAR name]
    PyAssign name value -> compile value ++ [STORE_VAR name]
    PyBinOp op left right -> compile left ++ compile right ++ [BINARY_OP op]
    PyFuncCall name args -> concatMap compile args ++ [CALL name (length args)]
    PyReturn expr -> compile expr ++ [RETURN]
    PyFuncDef name params body ->
        let func = PyFunction params body Map.empty
        in [LOAD_CONST func, STORE_VAR name]
    PyIf cond thenExpr elseExpr -> 
        let thenCode = compile thenExpr
            elseCode = compile elseExpr
            condCode = compile cond
        in condCode ++ [JUMP_IF_FALSE (length thenCode + 1)] 
           ++ thenCode ++ [JUMP (length elseCode)] ++ elseCode
    PyBlock exprs ->
        concatMap compile exprs
    _ -> error $ "Not implemented: " ++ show expr 