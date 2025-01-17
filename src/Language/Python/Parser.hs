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
    expr <- try parseBinaryOp 
        <|> try parseFuncCall 
        <|> try parseLiteral 
        <|> parseVariable
    skipSpaces
    return expr

parseBinaryOp :: Parser PyExpr
parseBinaryOp = chainl1 parseExpr2 parseOp
  where
    parseExpr2 = try parseFuncCall 
        <|> try parseLiteral 
        <|> parseVariable
    parseOp = do
        skipSpaces
        op <- parseOperator
        skipSpaces
        return $ PyBinOp op

parseOperator :: Parser String
parseOperator = choice [
    try (string "+"),
    try (string "-"),
    try (string "*"),
    try (string "/")
    ]

-- Parser pour les listes
parseList :: Parser PyValue
parseList = do
    char '['
    skipSpaces
    elements <- sepBy parseValue (char ',' >> skipSpaces)
    skipSpaces
    char ']'
    return $ PyList elements

-- Parser pour les valeurs Python
parseValue :: Parser PyValue
parseValue = try parseString
    <|> try parseNumber
    <|> try parseBool
    <|> try parseNone
    <|> parseList

-- Parser pour les littéraux
parseLiteral :: Parser PyExpr
parseLiteral = do
    val <- parseValue
    return $ PyLit val

parseString :: Parser PyValue
parseString = do
    char '"'
    s <- many (noneOf "\"")
    char '"'
    return $ PyString s

parseNumber :: Parser PyValue
parseNumber = do
    digits <- many1 digit
    return $ PyInt (read digits)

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
    args <- sepBy parseExpr (char ',' >> skipSpaces)
    _ <- char ')'
    return $ PyFuncCall name args
  where
    parseIdentifier = do
        first <- letter
        rest <- many (alphaNum <|> char '_')
        return (first:rest)

-- Parser pour un programme Python complet
parseProgram :: Parser [PyExpr]
parseProgram = do
    skipSpaces
    exprs <- sepBy parseExpr skipSpaces
    skipSpaces
    eof
    return exprs

-- Point d'entrée principal
parsePython :: String -> Either ParseError [PyExpr]
parsePython = parse parseProgram "python"
