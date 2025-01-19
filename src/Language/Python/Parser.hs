module Language.Python.Parser
    ( parsePython
    , expr
    , program
    ) where

import Text.ParserCombinators.Parsec hiding (spaces)
import Text.ParserCombinators.Parsec.Expr
import Control.Monad (void, when)
import Language.Python.Types
import qualified Text.ParserCombinators.Parsec.Token as P
import Text.ParserCombinators.Parsec.Language (emptyDef)
import Data.Functor.Identity (Identity)

-- Configuration du lexer Python
pythonDef :: P.GenLanguageDef String u Identity
pythonDef = emptyDef
    { P.commentStart   = "\"\"\""
    , P.commentEnd     = "\"\"\""
    , P.commentLine    = "#"
    , P.nestedComments = True
    , P.identStart     = letter <|> char '_'
    , P.identLetter    = alphaNum <|> char '_'
    , P.reservedNames  = ["def", "return", "True", "False", "None"]
    , P.reservedOpNames = ["+", "-", "*", "/", "=", "==", "!=", "**"]
    }

lexer :: P.GenTokenParser String u Identity
lexer = P.makeTokenParser pythonDef

-- Extracteurs de tokens avec signatures de type
identifier :: Parser String
identifier = P.identifier lexer

reserved :: String -> Parser ()
reserved = P.reserved lexer

reservedOp :: String -> Parser ()
reservedOp = P.reservedOp lexer

integer :: Parser Integer
integer = P.integer lexer

float :: Parser Double
float = P.float lexer

stringLit :: Parser String
stringLit = P.stringLiteral lexer

parens :: Parser a -> Parser a
parens = P.parens lexer

brackets :: Parser a -> Parser a
brackets = P.brackets lexer

whiteSpace :: Parser ()
whiteSpace = P.whiteSpace lexer

comma :: Parser String
comma = P.comma lexer

-- Gestion des espaces et nouvelles lignes
endLine :: Parser ()
endLine = void $ many1 (char '\n')

-- Parser pour les f-strings
fstring :: Parser PyValue
fstring = do
    char 'f'
    char '"'
    parts <- many (try fstringExpr <|> try fstringText)
    char '"'
    return $ PyString $ concat parts
  where
    fstringExpr = do
        char '{'
        e <- expr
        char '}'
        return $ show e
    fstringText = many1 (noneOf "{}\"\n")

-- Expressions avec opérateur de puissance
expr :: Parser PyExpr
expr = buildExpressionParser operators term <?> "expression"
  where
    operators = [ [Prefix (reservedOp "-" >> return (PyUnaryOp "-"))]
                , [Infix (reservedOp "**" >> return PyPower) AssocRight]
                , [Infix (reservedOp "*" >> return (PyBinOp "*")) AssocLeft,
                   Infix (reservedOp "/" >> return (PyBinOp "/")) AssocLeft]
                , [Infix (reservedOp "+" >> return (PyBinOp "+")) AssocLeft,
                   Infix (reservedOp "-" >> return (PyBinOp "-")) AssocLeft]
                ]

term :: Parser PyExpr
term = try functionCall
    <|> try variable
    <|> literal
    <|> parens expr

-- Valeurs littérales
literal :: Parser PyExpr
literal = PyLit <$> (
    try (PyFloat <$> float)
    <|> try (PyInt <$> integer)
    <|> try (PyString <$> stringLit)
    <|> try (PyBool True <$ reserved "True")
    <|> try (PyBool False <$ reserved "False")
    <|> try (PyNone <$ reserved "None")
    <|> try (PyList <$> brackets (sepBy literalValue comma))
    )
  where
    literalValue = do
        e <- expr
        case e of
            PyLit v -> return v
            _ -> fail "Expected literal value in list"

-- Variables et assignations
variable :: Parser PyExpr
variable = PyVar <$> identifier

assignment :: Parser PyExpr
assignment = do
    name <- identifier
    whiteSpace
    reservedOp "="
    whiteSpace
    value <- expr
    return $ PyAssign name value

-- Fonctions
functionDef :: Parser PyExpr
functionDef = do
    whiteSpace
    reserved "def"
    name <- identifier
    params <- parens (sepBy identifier comma)
    whiteSpace
    char ':'
    endLine
    body <- indentedBlock
    return $ PyFuncDef name params body

functionCall :: Parser PyExpr
functionCall = do
    name <- identifier
    args <- parens (sepBy expr comma)
    return $ PyFuncCall name args

-- Programme complet
program :: Parser [PyExpr]
program = do
    whiteSpace
    stmts <- many (try functionDef <|> try statement)
    eof
    return stmts

-- Instructions
statement :: Parser PyExpr
statement = do
    whiteSpace
    stmt <- try assignment
        <|> try functionCall
        <|> expr
    optional endLine
    return stmt

-- Gestion des blocs indentés
indentedBlock :: Parser PyExpr
indentedBlock = do
    stmts <- many1 indentedLine
    return $ if length stmts == 1 
        then head stmts 
        else PyBlock stmts

indentedLine :: Parser PyExpr
indentedLine = do
    spaces <- many (char ' ')
    when (length spaces < 4) $ fail "Expected indentation"
    stmt <- try returnStmt <|> try statement
    optional endLine
    return stmt

-- Return statement
returnStmt :: Parser PyExpr
returnStmt = do
    reserved "return"
    whiteSpace
    expr <- expr
    return $ PyReturn expr

-- Point d'entrée principal
parsePython :: String -> Either ParseError [PyExpr]
parsePython = parse (do
    result <- program
    eof
    return result) "python"
