module Environment (Env, emptyEnv, lookupVar, defineVar) where

import           Control.Monad.Except
import           Control.Monad.Reader
import           Data.IORef
import qualified Data.Map             as Map
import           Types

emptyEnv :: [(String, Value)] -> IO Env
emptyEnv primitives = do
    env <- newIORef Map.empty
    modifyIORef env (Map.union (Map.fromList primitives))
    return env

lookupVar :: String -> Eval Value
lookupVar var = do
    env <- ask
    envMap <- liftIO $ readIORef env
    case Map.lookup var envMap of
        Just val -> return val
        Nothing  -> throwError $ UnboundVariable var

defineVar :: String -> Value -> Eval Value
defineVar var val = do
    env <- ask
    liftIO $ modifyIORef env (Map.insert var val)
    return val
