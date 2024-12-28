module Common.Environment.Types (
    defineVar,
    lookupVar,
    emptyEnv,
    initEnv,
    Env,
    EvalContext(..),
    Eval
) where

import           Common.Types
import           Control.Monad.Except
import           Control.Monad.Reader
import           Data.IORef
import qualified Data.Map             as Map

-- | Crée un environnement vide
emptyEnv :: IO Env
emptyEnv = newIORef Map.empty

-- | Initialise un environnement avec des primitives
initEnv :: [(String, Value)] -> IO Env
initEnv primitives = do
    env <- emptyEnv
    modifyIORef env (Map.union (Map.fromList primitives))
    return env

-- | Définit une variable dans l'environnement
defineVar :: String -> Value -> Eval Value
defineVar var val = do
    ctx <- ask
    let env = envRef ctx
    envMap <- liftIO $ readIORef env
    case Map.lookup var envMap of
        Just (PrimFunc _) ->
            throwError $ InvalidArguments "Cannot redefine primitive function"
        _ -> do
            liftIO $ modifyIORef env (Map.insert var val)
            return val

-- | Recherche une variable dans l'environnement
lookupVar :: String -> Eval Value
lookupVar var = do
    ctx <- ask
    let env = envRef ctx
    envMap <- liftIO $ readIORef env
    case Map.lookup var envMap of
        Just val -> return val
        Nothing  -> throwError $ UnboundVariable var
