module Language.C.Parser
    ( parseC
    , CExpr(..)
    ) where

import Text.ParserCombinators.Parsec
import Control.Monad (void)
import Language.C.Types

-- Espaces et commentaires
whitespace :: Parser ()
whitespace = void $ many1 $ oneOf " \t\r\n"

comment :: Parser ()
comment = do
    try (string "//") <|> string "#"
    skipMany (noneOf "\n")
    void $ char '\n'
    return ()

skipSpaces :: Parser ()
skipSpaces = skipMany (try whitespace <|> try comment)

-- Parsers de base
identifier :: Parser String
identifier = do
    first <- letter <|> char '_'
    rest <- many (alphaNum <|> char '_')
    return (first:rest)

number :: Parser Integer
number = read <$> many1 digit

-- Expressions
parseInclude :: Parser CExpr
parseInclude = do
    string "#include"
    skipSpaces
    char '<'
    path <- many1 (noneOf ">")
    char '>'
    return $ CInclude path

parseAtom :: Parser CExpr
parseAtom = (CInt <$> number) <|> (CVar <$> identifier)

parseExpr :: Parser CExpr
parseExpr = do
    skipSpaces
    expr <- parseInclude
        <|> try parseBinOp
        <|> try parseAssign
        <|> try parseControl
        <|> parseAtom
    skipSpaces
    return expr

parseBinOp :: Parser CExpr
parseBinOp = do
    left <- parseAtom
    skipSpaces
    op <- choice $ map string ["+", "-", "*", "/", "%", "==", "!=", "<", ">", "<=", ">=", "&&", "||"]
    skipSpaces
    right <- parseExpr
    return $ CBinOp op left right

parseAssign :: Parser CExpr
parseAssign = do
    var <- identifier
    skipSpaces
    char '='
    skipSpaces
    expr <- parseExpr
    return $ CAssign var expr

parseControl :: Parser CExpr
parseControl = try parseIf <|> try parseWhile <|> parseFor

parseIf :: Parser CExpr
parseIf = do
    string "if"
    skipSpaces
    char '('
    cond <- parseExpr
    char ')'
    skipSpaces
    conseq <- parseBlock
    skipSpaces
    string "else"
    skipSpaces
    alt <- parseBlock
    return $ CIf cond conseq alt

parseWhile :: Parser CExpr
parseWhile = do
    string "while"
    skipSpaces
    char '('
    cond <- parseExpr
    char ')'
    skipSpaces
    body <- parseBlock
    return $ CWhile cond body

parseFor :: Parser CExpr
parseFor = do
    string "for"
    skipSpaces
    char '('
    init_ <- parseExpr
    char ';'
    skipSpaces
    cond <- parseExpr
    char ';'
    skipSpaces
    step <- parseExpr
    char ')'
    skipSpaces
    body <- parseBlock
    return $ CFor init_ cond step body

parseBlock :: Parser CExpr
parseBlock = do
    char '{'
    skipSpaces
    exprs <- sepEndBy parseExpr (char ';' >> skipSpaces)
    char '}'
    return $ CBlock exprs

-- Interface publique
parseC :: String -> Either ParseError [CExpr]
parseC input = parse (skipSpaces >> sepEndBy parseExpr (char ';' >> skipSpaces) <* eof) "C" input
