module Language.Python.Parser
    ( parsePython
    , parseExpr
    , parseProgram
    ) where

import Text.ParserCombinators.Parsec hiding (spaces)
import Control.Monad (void)
import Language.Python.Types

-- Espaces et commentaires
whitespace :: Parser ()
whitespace = void $ many1 $ oneOf " \t\r"

lineEnd :: Parser ()
lineEnd = void $ char '\n'

comment :: Parser ()
comment = do
    _ <- char '#'
    skipMany (noneOf "\n")
    return ()

skipSpaces :: Parser ()
skipSpaces = skipMany (try whitespace <|> try comment <|> try lineEnd)

-- Parser de base pour les expressions Python
parseExpr :: Parser PyExpr
parseExpr = do
    skipSpaces
    expr <- try parseFuncCall <|> parseLiteral <|> parseVariable
    skipSpaces
    return expr

parseLiteral :: Parser PyExpr
parseLiteral = PyLit <$> (parseNumber <|> parseString <|> parseBool <|> parseNone)

parseNumber :: Parser PyValue
parseNumber = do
    digits <- many1 digit
    return $ PyInt (read digits)

parseString :: Parser PyValue
parseString = do
    char '"'
    content <- many (noneOf "\"")
    char '"'
    return $ PyString content

parseBool :: Parser PyValue
parseBool = do
    val <- string "True" <|> string "False"
    return $ PyBool (val == "True")

parseNone :: Parser PyValue
parseNone = string "None" >> return PyNone

parseVariable :: Parser PyExpr
parseVariable = do
    first <- letter
    rest <- many (alphaNum <|> char '_')
    return $ PyVar (first:rest)

parseFuncCall :: Parser PyExpr
parseFuncCall = do
    name <- parseIdentifier
    _ <- char '('
    args <- parseArgs
    _ <- char ')'
    return $ PyFuncCall name args
  where
    parseIdentifier = do
        first <- letter
        rest <- many (alphaNum <|> char '_')
        return (first:rest)
    
    parseArgs = sepBy parseExpr (char ',' >> skipSpaces)

-- Parser pour un programme Python complet (plusieurs expressions)
parseProgram :: Parser [PyExpr]
parseProgram = do
    skipSpaces
    exprs <- sepEndBy parseExpr skipSpaces
    eof
    return exprs

-- Point d'entrée principal
parsePython :: String -> Either ParseError [PyExpr]
parsePython = parse parseProgram "python"
