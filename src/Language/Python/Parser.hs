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
import Debug.Trace (trace)
import Data.Maybe (fromMaybe)

-- Définition des règles lexicales pour le langage Python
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

-- Création du lexer à partir des règles définies
lexer :: P.GenTokenParser String u Identity
lexer = P.makeTokenParser pythonDef

-- Fonctions utilitaires pour l'analyse lexicale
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

-- Analyse d'une fin de ligne
endLine :: Parser ()
endLine = void $ many1 (char '\n')

-- Analyse des f-strings (chaînes formatées)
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

-- Analyse des expressions avec priorité des opérateurs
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

-- Analyse des termes de base d'une expression
term :: Parser PyExpr
term = try functionCall
    <|> try variable
    <|> literal
    <|> parens expr

-- Analyse des valeurs littérales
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

-- Analyse des variables
variable :: Parser PyExpr
variable = PyVar <$> identifier

-- Analyse des assignations
assignment :: Parser PyExpr
assignment = do
    name <- identifier
    whiteSpace
    reservedOp "="
    whiteSpace
    value <- expr
    return $ PyAssign name value

-- Analyse des définitions de fonctions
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

-- Analyse des appels de fonctions
functionCall :: Parser PyExpr
functionCall = do
    name <- identifier
    args <- parens (sepBy expr comma)
    return $ PyFuncCall name args

-- Analyse d'un programme complet
program :: Parser [PyExpr]
program = do
    whiteSpace
    stmts <- many (try functionDef <|> try statement)
    eof
    return stmts

-- Analyse des instructions
statement :: Parser PyExpr
statement = try ifStatement
        <|> try whileStatement
        <|> try assignment
        <|> expr

-- Gestion des blocs indentés
indentedBlock :: Parser PyExpr
indentedBlock = do
    stmts <- many1 indentedLine
    return $ if length stmts == 1 
        then head stmts 
        else PyBlock stmts

-- Analyse d'une ligne indentée
indentedLine :: Parser PyExpr
indentedLine = do
    indent <- many (char ' ')
    let n = length indent
    when (n /= 4) $
        fail "Expected indentation of 4 spaces"
    stmt <- try returnStmt <|> try statement 
    optional endLine
    return stmt

-- Analyse d'une instruction return
returnStmt :: Parser PyExpr
returnStmt = do
    reserved "return"
    whiteSpace
    expr <- expr
    return $ PyReturn expr

-- Modifier les parseurs pour les structures de contrôle
ifStatement :: Parser PyExpr
ifStatement = do
    reserved "if"
    condition <- expr
    char ':'
    whiteSpace
    thenBlock <- block
    optional endLine
    elseBlock <- optionMaybe (do
        reserved "else"
        char ':'
        whiteSpace
        block)
    -- Convertir les blocs en PyBlock
    return $ PyIf condition 
                 (PyBlock thenBlock) 
                 (maybe (PyBlock []) PyBlock elseBlock)

whileStatement :: Parser PyExpr
whileStatement = do
    reserved "while"
    condition <- expr
    char ':'
    whiteSpace
    bodyStmts <- block
    -- Convertir le bloc en PyBlock
    return $ PyWhile condition (PyBlock bodyStmts)

block :: Parser [PyExpr]
block = do
    indent
    stmts <- many1 (do
        stmt <- statement
        optional endLine
        return stmt)
    dedent
    return stmts

-- Point d'entrée principal du parser
parsePython :: String -> Either ParseError [PyExpr]
parsePython = parse (do
    result <- program
    eof
    return result) "python"

-- Ajouter ces fonctions utilitaires au début du fichier, après les imports
colon :: Parser String
colon = P.colon lexer

indent :: Parser ()
indent = do
    spaces <- many (char ' ')
    when (length spaces /= 4) $
        fail "Expected indentation of 4 spaces"

dedent :: Parser ()
dedent = return ()  -- Pour l'instant, on simplifie la gestion de l'indentation