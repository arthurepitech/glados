module Language.C.Include
    ( processIncludes
    ) where

import System.FilePath ((</>))
import System.Directory (doesFileExist)
import Language.C.Types
import Language.C.Parser

processIncludes :: FilePath -> [CExpr] -> CEnv -> IO CEnv
processIncludes currentPath exprs env = do
    let dir = takeDirectory currentPath
    foldl (processInclude dir) (return env) exprs
  where
    processInclude :: FilePath -> IO CEnv -> CExpr -> IO CEnv
    processInclude dir envIO (CInclude path) = do
        env <- envIO
        let fullPath = dir </> path
        exists <- doesFileExist fullPath
        if exists
            then do
                content <- readFile fullPath
                case parseC content of
                    Left err -> print err >> return env
                    Right includedExprs -> 
                        processIncludes fullPath includedExprs env
            else do
                putStrLn $ "Warning: Include file not found: " ++ fullPath
                return env
    processInclude _ envIO _ = envIO 