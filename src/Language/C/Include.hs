module Language.C.Include
    ( processIncludes
    ) where

import Control.Monad (foldM)
import System.FilePath (takeDirectory, (</>))
import System.Directory (doesFileExist)
import Language.C.Types
import Language.C.Parser
import Language.C.Evaluator

processIncludes :: FilePath -> [CExpr] -> CEnv -> IO CEnv
processIncludes currentPath exprs env = do
    let dir = takeDirectory currentPath
    foldM (handleExpr dir) env exprs
  where
    handleExpr :: FilePath -> CEnv -> CExpr -> IO CEnv
    handleExpr dir currentEnv (CInclude path) = do
        let fullPath = if head path == '.'
                      then dir </> tail path
                      else dir </> path
        exists <- doesFileExist fullPath
        if exists
            then do
                content <- readFile fullPath
                case parseC content of
                    Left err -> do
                        putStrLn $ "Warning: Parse error in " ++ fullPath ++ ": " ++ show err
                        return currentEnv
                    Right includedExprs -> do
                        -- Évalue toutes les expressions du fichier inclus
                        foldM evalExpr currentEnv includedExprs
            else do
                putStrLn $ "Warning: Include file not found: " ++ fullPath
                return currentEnv
    handleExpr _ env _ = return env

    evalExpr :: CEnv -> CExpr -> IO CEnv
    evalExpr e expr = do
        result <- evalCExpr expr e
        case result of
            Left err -> do
                putStrLn $ "Warning: " ++ err
                return e
            Right (_, newEnv) -> return newEnv 