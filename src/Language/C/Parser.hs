module Language.C.Parser
    ( parseC
    ) where

import Text.ParserCombinators.Parsec
import Control.Monad (void)
import Language.C.Types

-- Espaces et commentaires
whitespace :: Parser ()
whitespace = void $ many1 $ oneOf " \t\r\n"

comment :: Parser ()
comment = do
    _ <- try (string "//") <|> string "#"
    skipMany (noneOf "\n")
    _ <- char '\n'
    return ()

skipSpaces :: Parser ()
skipSpaces = skipMany (try whitespace <|> try comment)

-- Types C
cType :: Parser String
cType = try (string "void")
    <|> try (string "int")
    <|> try (string "char")
    <|> (string "char*")

-- Déclaration de fonction
parseFuncDecl :: Parser CExpr
parseFuncDecl = do
    retType <- cType
    skipSpaces
    name <- identifier
    skipSpaces
    _ <- char '('
    params <- sepBy parseParam (char ',' >> skipSpaces)
    _ <- char ')'
    skipSpaces
    body <- parseBlock
    return $ CFuncDef retType name params body
  where
    parseParam = do
        pType <- cType
        skipSpaces
        pName <- identifier
        return (pType, pName)

-- Parsers de base
identifier :: Parser String
identifier = do
    first <- letter <|> char '_'
    rest <- many (alphaNum <|> char '_')
    return (first:rest)

-- Ajout de parseAtom
parseAtom :: Parser CExpr
parseAtom = try literal <|> (CVar <$> identifier)

-- Littéraux
literal :: Parser CExpr
literal = CLit <$> (intLiteral <|> charLiteral <|> stringLiteral)
  where
    intLiteral = CLInt . read <$> many1 digit
    charLiteral = CLChar <$> (char '\'' *> noneOf "'" <* char '\'')
    stringLiteral = CLString <$> (char '"' *> many (noneOf "\"") <* char '"')

-- Opérateurs
operator :: Parser COperator
operator = choice 
    [ CAdd <$ string "+"
    , CSub <$ string "-"
    , CMul <$ string "*"
    , CDiv <$ string "/"
    , CMod <$ string "%"
    , CEq  <$ try (string "==")
    , CNeq <$ try (string "!=")
    , CLte <$ try (string "<=")
    , CGte <$ try (string ">=")
    , CLt  <$ string "<"
    , CGt  <$ string ">"
    , CAnd <$ try (string "&&")
    , COr  <$ try (string "||")
    ]

-- Expressions
parseInclude :: Parser CExpr
parseInclude = do
    _ <- string "#include"
    skipSpaces
    _ <- char '<'
    path <- many1 (noneOf ">")
    _ <- char '>'
    skipSpaces
    return $ CInclude path

parseReturn :: Parser CExpr
parseReturn = do
    _ <- string "return"
    skipSpaces
    expr <- parseExpr
    return $ CReturn expr

parseBinary :: Parser CExpr
parseBinary = do
    left <- parseAtom
    skipSpaces
    op <- operator
    skipSpaces
    right <- parseExpr
    return $ CBinary op left right

parseAssign :: Parser CExpr
parseAssign = do
    var <- identifier
    skipSpaces
    _ <- char '='
    skipSpaces
    expr <- parseExpr
    return $ CAssign var expr

parseFuncCall :: Parser CExpr
parseFuncCall = do
    name <- identifier
    _ <- char '('
    args <- sepBy parseExpr (char ',' >> skipSpaces)
    _ <- char ')'
    return $ CFuncCall name args

parseControl :: Parser CExpr
parseControl = try parseIf <|> try parseWhile <|> parseFor

parseIf :: Parser CExpr
parseIf = do
    _ <- string "if"
    skipSpaces
    _ <- char '('
    cond <- parseExpr
    _ <- char ')'
    skipSpaces
    conseq <- parseBlock
    skipSpaces
    _ <- string "else"
    skipSpaces
    alt <- parseBlock
    return $ CIf cond conseq alt

parseWhile :: Parser CExpr
parseWhile = do
    _ <- string "while"
    skipSpaces
    _ <- char '('
    cond <- parseExpr
    _ <- char ')'
    skipSpaces
    body <- parseBlock
    return $ CWhile cond body

parseFor :: Parser CExpr
parseFor = do
    _ <- string "for"
    skipSpaces
    _ <- char '('
    init_ <- parseExpr
    _ <- char ';'
    skipSpaces
    cond <- parseExpr
    _ <- char ';'
    skipSpaces
    step <- parseExpr
    _ <- char ')'
    skipSpaces
    body <- parseBlock
    return $ CFor init_ cond step body

parseBlock :: Parser CExpr
parseBlock = do
    _ <- char '{'
    skipSpaces
    exprs <- sepEndBy parseExpr (char ';' >> skipSpaces)
    _ <- char '}'
    return $ CBlock exprs

-- Déclaration de variable
parseVarDecl :: Parser CExpr
parseVarDecl = do
    varType <- cType
    skipSpaces
    name <- identifier
    skipSpaces
    option (CAssign name (CLit (CLInt 0)))  -- Valeur par défaut
           (do _ <- char '='
               skipSpaces
               expr <- parseExpr
               return $ CAssign name expr)

-- Modifier parseExpr pour inclure parseVarDecl
parseExpr :: Parser CExpr
parseExpr = try parseVarDecl
    <|> try parseInclude
    <|> try parseFuncDecl
    <|> try parseReturn
    <|> try parseBinary
    <|> try parseAssign
    <|> try parseFuncCall
    <|> try parseControl
    <|> parseAtom

-- Interface publique
parseC :: String -> Either ParseError [CExpr]
parseC = parse (skipSpaces >> many (parseExpr <* optional (char ';') <* skipSpaces)) "C"
