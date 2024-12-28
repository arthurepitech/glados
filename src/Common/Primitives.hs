module Common.Primitives (
    PrimitiveFunc,
    initPrimitives,
    foldNumericOp,
    numericAdd,
    numericSub,
    numericMul,
    numericDiv,
    numericMod,
    eq,
    lessThan,
    greaterThan,
    lessOrEqual,
    greaterOrEqual,
    notFunc,
    andFunc,
    orFunc,
    stringAppend,
    stringLength,
    listFunc,
    carFunc,
    cdrFunc,
    consFunc,
    appendFunc,
    lengthFunc,
    nullFunc,
    isListFunc,
    isSymbolFunc,
    factFunc,
    diffFunc,
    makeListFunc,
    setCarFunc
) where

import           Common.Environment.Types (defineVar)
import           Common.Types
import           Control.Monad.Except
import           Control.Monad.Reader
import           Data.IORef
import qualified Data.Map                 as Map

-- | Type représentant une fonction primitive qui prend une liste de valeurs et retourne une valeur dans le contexte Eval
type PrimitiveFunc = [Value] -> Eval Value

-- | Fonctions utilitaires pour les opérations numériques
-- | Applique une opération binaire sur une liste de valeurs numériques
foldNumericOp :: (Integer -> Integer -> Integer) -> Integer -> [Value] -> Eval Value
foldNumericOp _ acc [] = return $ IntVal acc
foldNumericOp op acc (IntVal x : xs) = foldNumericOp op (acc `op` x) xs
foldNumericOp _ _ (v : _) = throwError $ TypeMismatch "Integer" (getType v)

-- | Opérations numériques de base
-- | Addition: prend une liste de nombres et retourne leur somme
numericAdd :: PrimitiveFunc
numericAdd []   = throwError $ InvalidArguments "Wrong number of arguments"
numericAdd [_]  = throwError $ InvalidArguments "Wrong number of arguments"
numericAdd vals = foldNumericOp (+) 0 vals

-- | Soustraction: prend une liste de nombres et retourne leur différence
numericSub :: PrimitiveFunc
numericSub [] = throwError $ InvalidArguments "Invalid arguments to -"
numericSub [IntVal x] = return $ IntVal (-x)
numericSub (IntVal x : xs) = foldNumericOp (-) x xs
numericSub _ = throwError $ InvalidArguments "Invalid arguments to -"

-- | Multiplication: prend une liste de nombres et retourne leur produit
numericMul :: PrimitiveFunc
numericMul = foldNumericOp (*) 1

-- | Division: divise deux nombres entiers
numericDiv :: PrimitiveFunc
numericDiv [IntVal _, IntVal 0] = throwError DivisionByZero
numericDiv [IntVal x, IntVal y] = return $ IntVal (x `div` y)
numericDiv [IntVal _] = throwError $ InvalidArguments "Wrong number of arguments"
numericDiv [x, y] = throwError $ TypeMismatch "Integer" (if getType x /= "Integer" then getType x else getType y)
numericDiv _ = throwError $ InvalidArguments "Wrong number of arguments"

-- | Modulo: retourne le reste de la division de deux nombres
numericMod :: PrimitiveFunc
numericMod [IntVal x, IntVal y]
    | y == 0 = throwError DivisionByZero
    | x < 0 = throwError $ InvalidArguments "Negative modulo not allowed"
    | otherwise = return $ IntVal (x `mod` y)
numericMod [x, y] = throwError $ TypeMismatch "Integer" (if getType x /= "Integer" then getType x else getType y)
numericMod _ = throwError $ InvalidArguments "Wrong number of arguments"

-- | Opérations de comparaison de base
-- | Égalité: vérifie si deux valeurs sont égales
eq :: PrimitiveFunc
eq [StringVal _, IntVal _] = throwError $ TypeMismatch "String" "Integer"
eq [IntVal _, StringVal _] = throwError $ TypeMismatch "String" "Integer"
eq [BoolVal _, IntVal _] = throwError $ TypeMismatch "Boolean" "Integer"
eq [IntVal _, BoolVal _] = throwError $ TypeMismatch "Boolean" "Integer"
eq [x, y] = return $ BoolVal (x == y)
eq _ = throwError $ InvalidArguments "Invalid arguments to eq?"

-- | Inférieur: vérifie si le premier nombre est inférieur au second
lessThan :: PrimitiveFunc
lessThan [IntVal x, IntVal y] = return $ BoolVal (x < y)
lessThan [_, BoolVal _] = throwError $ TypeMismatch "Integer" "Boolean"
lessThan [x, _] = throwError $ TypeMismatch "Integer" (getType x)
lessThan _ = throwError $ InvalidArguments "Invalid arguments to <"

-- | Supérieur: vérifie si le premier nombre est supérieur au second
greaterThan :: PrimitiveFunc
greaterThan [IntVal x, IntVal y] = return $ BoolVal (x > y)
greaterThan [BoolVal _, IntVal _] = throwError $ TypeMismatch "Boolean" "Integer"
greaterThan [x, _] = throwError $ TypeMismatch "Integer" (getType x)
greaterThan _ = throwError $ InvalidArguments "Invalid arguments to >"

-- | Inférieur ou égal: vérifie si le premier nombre est inférieur ou égal au second
lessOrEqual :: PrimitiveFunc
lessOrEqual [IntVal x, IntVal y] = return $ BoolVal (x <= y)
lessOrEqual [StringVal _, IntVal _] = throwError $ TypeMismatch "String" "Integer"
lessOrEqual [x, _] = throwError $ TypeMismatch "Integer" (getType x)
lessOrEqual _ = throwError $ InvalidArguments "Invalid arguments to <="

-- | Supérieur ou égal: vérifie si le premier nombre est supérieur ou égal au second
greaterOrEqual :: PrimitiveFunc
greaterOrEqual [IntVal x, IntVal y] = return $ BoolVal (x >= y)
greaterOrEqual [x, y] = throwError $ TypeMismatch (getType y) (getType x)
greaterOrEqual _ = throwError $ InvalidArguments "Invalid arguments to >="

-- | Opérations logiques de base
-- | Not: inverse une valeur booléenne
notFunc :: PrimitiveFunc
notFunc [BoolVal x] = return $ BoolVal (not x)
notFunc [x]         = throwError $ TypeMismatch "Boolean" (getType x)
notFunc _           = throwError $ InvalidArguments "Invalid arguments to not"

-- | And: retourne la conjonction de valeurs booléennes
andFunc :: PrimitiveFunc
andFunc [] = return $ BoolVal True
andFunc (BoolVal x : xs) = if not x
    then return $ BoolVal False
    else andFunc xs
andFunc (x:_) = throwError $ TypeMismatch "Boolean" (getType x)

-- | Or: retourne la disjonction de valeurs booléennes
orFunc :: PrimitiveFunc
orFunc [] = return $ BoolVal False
orFunc (BoolVal x : xs) = if x
    then return $ BoolVal True
    else orFunc xs
orFunc (x:_) = throwError $ TypeMismatch "Boolean" (getType x)

-- | Opérations sur les chaînes de base
-- | Concaténation: combine deux chaînes de caractères
stringAppend :: PrimitiveFunc
stringAppend [] = return $ StringVal ""
stringAppend [StringVal s1, StringVal s2] = return $ StringVal (s1 ++ s2)
stringAppend [StringVal _, x] = throwError $ TypeMismatch "String" (getType x)
stringAppend [x, _] = throwError $ TypeMismatch "String" (getType x)
stringAppend _ = throwError $ InvalidArguments "Too many arguments for string-append"

-- | Longueur: retourne la longueur d'une chaîne
stringLength :: PrimitiveFunc
stringLength [StringVal s] = return $ IntVal (fromIntegral $ length s)
stringLength [x] = throwError $ TypeMismatch "String" (getType x)
stringLength _ = throwError $ InvalidArguments "Invalid arguments to string-length"

-- | Primitives pour les opérations sur les listes
-- | List: crée une nouvelle liste
listFunc :: PrimitiveFunc
listFunc = return . ListVal

-- | Car: retourne le premier élément d'une liste
carFunc :: PrimitiveFunc
carFunc [ListVal []] = throwError EmptyList
carFunc [ListVal (x:_)] = return x
carFunc [x] = throwError $ TypeMismatch "List" (getType x)
carFunc _ = throwError $ InvalidArguments "Invalid arguments to car"

-- | Cdr: retourne tous les éléments sauf le premier
cdrFunc :: PrimitiveFunc
cdrFunc [ListVal []] = throwError EmptyList
cdrFunc [ListVal (_:xs)] = return $ ListVal xs
cdrFunc [x] = throwError $ TypeMismatch "List" (getType x)
cdrFunc _ = throwError $ InvalidArguments "Invalid arguments to cdr"

-- | Cons: ajoute un élément au début d'une liste
consFunc :: PrimitiveFunc
consFunc [x, ListVal xs] = return $ ListVal (x:xs)
consFunc [_, x] = throwError $ TypeMismatch "List" (getType x)
consFunc _ = throwError $ InvalidArguments "Wrong number of arguments"

-- | Append: concatène deux listes
appendFunc :: PrimitiveFunc
appendFunc [ListVal xs, ListVal ys] = return $ ListVal (xs ++ ys)
appendFunc [ListVal _, x] = throwError $ TypeMismatch "List" (getType x)
appendFunc [x, _] = throwError $ TypeMismatch "List" (getType x)
appendFunc _ = throwError $ InvalidArguments "Invalid arguments to append"

-- | Length: retourne la longueur d'une liste
lengthFunc :: PrimitiveFunc
lengthFunc [ListVal xs] = do
    if detectCircular xs
        then throwError $ Default "Circular list detected"
        else return $ IntVal (fromIntegral $ length xs)
  where
    detectCircular :: [Value] -> Bool
    detectCircular = any isCircular

    isCircular :: Value -> Bool
    isCircular (SymbolVal _) = True
    isCircular (ListVal ys)  = any isCircular ys
    isCircular _             = False
lengthFunc [x] = throwError $ TypeMismatch "List" (getType x)
lengthFunc _ = throwError $ InvalidArguments "Invalid arguments to length"

-- | Null?: vérifie si une liste est vide
nullFunc :: PrimitiveFunc
nullFunc [ListVal []] = return $ BoolVal True
nullFunc [ListVal _] = return $ BoolVal False
nullFunc _ = throwError $ InvalidArguments "Invalid arguments to null?"

-- | List?: vérifie si une valeur est une liste
isListFunc :: PrimitiveFunc
isListFunc [ListVal _] = return $ BoolVal True
isListFunc [_] = return $ BoolVal False
isListFunc _ = throwError $ InvalidArguments "Invalid arguments to list?"

-- | Symbol?: vérifie si une valeur est un symbole
isSymbolFunc :: PrimitiveFunc
isSymbolFunc [SymbolVal _] = return $ BoolVal True
isSymbolFunc [_] = return $ BoolVal False
isSymbolFunc _ = throwError $ InvalidArguments "Invalid arguments to symbol?"

-- | Primitives pour les calculs spéciaux
-- | Fact: calcule la factorielle d'un nombre
factFunc :: PrimitiveFunc
factFunc [IntVal n]
    | n < 0 = throwError $ InvalidArguments "Factorial of negative number"
    | n > 1000 = throwError $ Default "Stack overflow"
    | otherwise = return $ IntVal (factorial n)
  where
    factorial 0 = 1
    factorial m = m * factorial (m-1)
factFunc _ = throwError $ InvalidArguments "Wrong number of arguments"

-- | Diff: vérifie si deux valeurs sont différentes
diffFunc :: PrimitiveFunc
diffFunc [x, y] = return $ BoolVal (x /= y)
diffFunc _      = throwError $ InvalidArguments "Invalid arguments to !="

-- | Make-list: crée une liste de n éléments identiques
makeListFunc :: PrimitiveFunc
makeListFunc [IntVal n, val]
    | n > 100000 = throwError $ Default "Memory limit exceeded"
    | otherwise = return $ ListVal (replicate (fromIntegral n) val)
makeListFunc _ = throwError $ InvalidArguments "Invalid arguments to make-list"

-- | Set-car!: modifie le premier élément d'une liste (non autorisé)
setCarFunc :: PrimitiveFunc
setCarFunc _ = throwError $ InvalidArguments "Mutation not allowed"

-- | Fonction d'initialisation des primitives
-- | Retourne une liste de tuples (nom, fonction) pour toutes les primitives disponibles
initPrimitives :: (Expr -> Eval Value) -> [(String, Value)]
initPrimitives evalFunc =
    [ ("+", PrimFunc numericAdd)
    , ("-", PrimFunc numericSub)
    , ("*", PrimFunc numericMul)
    , ("div", PrimFunc numericDiv)
    , ("mod", PrimFunc numericMod)
    , ("eq?", PrimFunc eq)
    , ("<", PrimFunc lessThan)
    , (">", PrimFunc greaterThan)
    , ("<=", PrimFunc lessOrEqual)
    , (">=", PrimFunc greaterOrEqual)
    , ("not", PrimFunc notFunc)
    , ("and", PrimFunc andFunc)
    , ("or", PrimFunc orFunc)
    , ("string-append", PrimFunc stringAppend)
    , ("string-length", PrimFunc stringLength)
    , ("list", PrimFunc listFunc)
    , ("car", PrimFunc carFunc)
    , ("cdr", PrimFunc cdrFunc)
    , ("cons", PrimFunc consFunc)
    , ("append", PrimFunc appendFunc)
    , ("length", PrimFunc lengthFunc)
    , ("null?", PrimFunc nullFunc)
    , ("list?", PrimFunc isListFunc)
    , ("symbol?", PrimFunc isSymbolFunc)
    , ("fact", PrimFunc factFunc)
    , ("!=", PrimFunc diffFunc)
    , ("map", PrimFunc (mapFunc evalFunc))
    , ("make-list", PrimFunc makeListFunc)
    , ("set-car!", PrimFunc setCarFunc)
    , ("=", PrimFunc eq)
    ]
  where
    mapFunc :: (Expr -> Eval Value) -> PrimitiveFunc
    mapFunc eval [FuncVal params body env, ListVal xs] = do
        results <- mapM (\x -> do
            newEnv <- liftIO $ newIORef Map.empty
            parentEnv <- liftIO $ readIORef env
            liftIO $ modifyIORef newEnv (Map.union parentEnv)
            ctx <- ask
            local (const $ EvalContext newEnv (recursionDepth ctx)) $ do
                _ <- defineVar (head params) x
                eval body) xs
        return $ ListVal results
    mapFunc _ _ = throwError $ InvalidArguments "Invalid arguments to map"
