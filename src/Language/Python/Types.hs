{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Language.Python.Types
    ( PyValue(..)
    , PyExpr(..)
    , PyEnv
    , PyEval
    , mkPyFunction
    , toFloat
    ) where

import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad.Except
import GHC.Generics (Generic)
import Data.Binary
import Data.Binary.Get (getWord8)
import Data.Binary.Put (putWord8)
import Data.List (genericLength)
import qualified Data.Text as T
import qualified Data.ByteString as BS

--------------------------------------------------------------------------------
--                         DEFINITION DES TYPES
--------------------------------------------------------------------------------

type PyEnv = Map.Map String PyValue
type PyEval = ReaderT PyEnv (ExceptT String IO)

-- Représente les différentes formes d'expressions Python
data PyExpr 
    = PyLit PyValue
    | PyVar String
    | PyAssign String PyExpr
    | PyBinOp String PyExpr PyExpr
    | PyUnaryOp String PyExpr
    | PyIf PyExpr PyExpr PyExpr
    | PyWhile PyExpr PyExpr
    | PyFor String PyExpr PyExpr
    | PyBlock [PyExpr]
    | PyFuncDef String [String] PyExpr
    | PyFuncCall String [PyExpr]
    | PyReturn PyExpr
    | PyFString String [PyExpr]
    | PyPower PyExpr PyExpr
    deriving (Show, Generic)

data PyValue
    = PyInt Integer
    | PyFloat Double
    | PyString String
    | PyBool Bool
    | PyList [PyValue]
    | PyDict (Map.Map String PyValue)
    | PyNone
    | PyFunction 
        { params  :: [String]
        , body    :: PyExpr
        , closure :: PyEnv
        }
    | PyPrimFunc String
    | PyReturnValue PyValue
    deriving (Show, Generic)

--------------------------------------------------------------------------------
--                          INSTANCES D'EQ
--------------------------------------------------------------------------------

instance Eq PyExpr where
    PyLit v1 == PyLit v2 = v1 == v2
    PyVar s1 == PyVar s2 = s1 == s2
    PyAssign n1 e1 == PyAssign n2 e2 = n1 == n2 && e1 == e2
    PyBinOp op1 l1 r1 == PyBinOp op2 l2 r2 = op1 == op2 && l1 == l2 && r1 == r2
    PyUnaryOp op1 e1 == PyUnaryOp op2 e2 = op1 == op2 && e1 == e2
    PyFuncDef n1 p1 b1 == PyFuncDef n2 p2 b2 = n1 == n2 && p1 == p2 && b1 == b2
    PyFuncCall n1 a1 == PyFuncCall n2 a2 = n1 == n2 && a1 == a2
    PyReturn e1 == PyReturn e2 = e1 == e2
    PyFString s1 p1 == PyFString s2 p2 = s1 == s2 && p1 == p2
    PyPower b1 e1 == PyPower b2 e2 = b1 == b2 && e1 == e2
    PyWhile c1 b1 == PyWhile c2 b2 = c1 == c2 && b1 == b2
    PyFor v1 it1 b1 == PyFor v2 it2 b2 = (v1 == v2) && (it1 == it2) && (b1 == b2)
    PyBlock es1 == PyBlock es2 = es1 == es2
    PyIf c1 t1 e1 == PyIf c2 t2 e2 = (c1 == c2) && (t1 == t2) && (e1 == e2)
    _ == _ = False

instance Eq PyValue where
    PyInt a == PyInt b = a == b
    PyFloat a == PyFloat b = a == b
    PyInt a == PyFloat b = fromIntegral a == b
    PyFloat a == PyInt b = a == fromIntegral b
    PyString a == PyString b = a == b
    PyBool a == PyBool b = a == b
    PyList a == PyList b = a == b
    PyNone == PyNone = True
    PyDict a == PyDict b = a == b
    PyReturnValue a == PyReturnValue b = a == b
    PyPrimFunc n1 == PyPrimFunc n2 = n1 == n2
    -- PyFunction pas triviale à comparer, on compare partiellement
    PyFunction p1 b1 _ == PyFunction p2 b2 _ =
        (p1 == p2) && (b1 == b2)
    _ == _ = False

--------------------------------------------------------------------------------
--                UTILS : mkPyFunction, toFloat, ...
--------------------------------------------------------------------------------

mkPyFunction :: [String] -> PyExpr -> PyEnv -> PyValue
mkPyFunction p b c = PyFunction 
    { params  = p
    , body    = b
    , closure = c
    }

toFloat :: PyValue -> Double
toFloat (PyInt n)   = fromIntegral n
toFloat (PyFloat f) = f
toFloat _           = error "Not a number"

--------------------------------------------------------------------------------
--           INSTANCES Binary PyExpr et Binary PyValue (MANUELLES)
--------------------------------------------------------------------------------

-- Pour (dé)sérialiser PyExpr, on utilise un "tag" par constructeur.
-- Attention à bien mettre le même ordre dans put et get.

instance Binary PyExpr where
  put expr = case expr of
    PyLit v -> do
      putWord8 0
      put v
    PyVar s -> do
      putWord8 1
      put s
    PyAssign s e -> do
      putWord8 2
      put s
      put e
    PyBinOp op l r -> do
      putWord8 3
      put op
      put l
      put r
    PyUnaryOp op e -> do
      putWord8 4
      put op
      put e
    PyIf c t e -> do
      putWord8 5
      put c
      put t
      put e
    PyWhile c b -> do
      putWord8 6
      put c
      put b
    PyFor var it bod -> do
      putWord8 7
      put var
      put it
      put bod
    PyBlock exprs -> do
      putWord8 8
      put (length exprs)  -- on stocke la taille
      mapM_ put exprs
    PyFuncDef name ps bod -> do
      putWord8 9
      put name
      put (length ps)
      mapM_ put ps
      put bod
    PyFuncCall name args -> do
      putWord8 10
      put name
      put (length args)
      mapM_ put args
    PyReturn e -> do
      putWord8 11
      put e
    PyFString s parts -> do
      putWord8 12
      put s
      put (length parts)
      mapM_ put parts
    PyPower b p -> do
      putWord8 13
      put b
      put p

  get = do
    tag <- getWord8
    case tag of
      0 -> PyLit <$> get
      1 -> PyVar <$> get
      2 -> PyAssign <$> get <*> get
      3 -> PyBinOp <$> get <*> get <*> get
      4 -> PyUnaryOp <$> get <*> get
      5 -> PyIf <$> get <*> get <*> get
      6 -> PyWhile <$> get <*> get
      7 -> PyFor <$> get <*> get <*> get
      8 -> do
        n <- get :: Get Int
        es <- sequence (replicate n get)
        return (PyBlock es)
      9 -> do
        fnName <- get
        n <- get :: Get Int
        ps <- sequence (replicate n get)
        bod <- get
        return (PyFuncDef fnName ps bod)
      10 -> do
        fnName <- get
        n <- get :: Get Int
        as <- sequence (replicate n get)
        return (PyFuncCall fnName as)
      11 -> PyReturn <$> get
      12 -> do
        fStr <- get
        nb <- get :: Get Int
        pts <- sequence (replicate nb get)
        return (PyFString fStr pts)
      13 -> PyPower <$> get <*> get
      _ -> fail $ "Unknown tag for PyExpr: " ++ show tag


-- Même principe pour PyValue.
-- On ignore le champ "closure" de PyFunction pour éviter la récursion infinie.
-- On le recharge vide (Map.empty).

instance Binary PyValue where
  put v = case v of
    PyInt i -> do
      putWord8 0
      put i
    PyFloat f -> do
      putWord8 1
      put f
    PyString s -> do
      putWord8 2
      put s
    PyBool b -> do
      putWord8 3
      put b
    PyList xs -> do
      putWord8 4
      put (length xs)
      mapM_ put xs
    PyDict d -> do
      putWord8 5
      let elems = Map.toList d
      put (length elems)
      mapM_ (\(k,vv)-> put k >> put vv) elems
    PyNone -> putWord8 6
    PyFunction ps bod _closure -> do
      -- on encode la liste de params + le body, pas la closure
      putWord8 7
      put (length ps)
      mapM_ put ps
      put bod
    PyPrimFunc s -> do
      putWord8 8
      put s
    PyReturnValue val -> do
      putWord8 9
      put val

  get = do
    tag <- getWord8
    case tag of
      0 -> PyInt <$> get
      1 -> PyFloat <$> get
      2 -> PyString <$> get
      3 -> PyBool <$> get
      4 -> do
        n <- get :: Get Int
        xs <- sequence (replicate n get)
        return (PyList xs)
      5 -> do
        n <- get :: Get Int
        kvs <- sequence (replicate n ((,) <$> get <*> get))
        return (PyDict (Map.fromList kvs))
      6 -> return PyNone
      7 -> do
        n <- get :: Get Int
        ps <- sequence (replicate n get)
        bod <- get
        -- On remet la closure à Map.empty
        let c = Map.empty
        return (PyFunction ps bod c)
      8 -> PyPrimFunc <$> get
      9 -> PyReturnValue <$> get
      _ -> fail $ "Unknown tag for PyValue: " ++ show tag