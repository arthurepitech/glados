module Interpreter.Parser where

import           Common.Types
import           Text.Parsec hiding (spaces)
import           Text.Parsec.Language (emptyDef)
import           Text.Parsec.String   (Parser)
import qualified Text.Parsec.Token    as Tok
import           Control.Monad (guard)

-- | Configuration du lexer
lexer :: Tok.TokenParser ()
lexer = Tok.makeTokenParser style
  where
    style = emptyDef {
        Tok.commentLine = ";",
        Tok.identStart = symbolStart,
        Tok.identLetter = symbolLetter,
        Tok.reservedNames = ["define", "lambda", "if", "quote", "list"],
        Tok.reservedOpNames = ["+", "-", "*", "div", "<", "=", ">", "!="],
        Tok.caseSensitive = True
    }

-- | Caractères autorisés pour les symboles
symbolStart :: Parser Char
symbolStart = letter <|> oneOf "+-*/<=>!_#$%&~^"

symbolLetter :: Parser Char
symbolLetter = alphaNum <|> oneOf "+-*/<=>!_#$%&~^?"

-- | Parsers de base
parens :: Parser a -> Parser a
parens = Tok.parens lexer

-- | Parser pour les nombres (avec gestion des négatifs)
parseNumber :: Parser SExpr
parseNumber = do
    sign <- optionMaybe (char '-')
    n <- Tok.natural lexer
    return $ SInt (maybe n (const (-n)) sign)

-- | Parser pour les booléens
parseBoolean :: Parser SExpr
parseBoolean = do
    _ <- char '#'
    b <- oneOf "tf"
    return $ SBool (b == 't')

-- | Parser pour les chaînes avec gestion complète des caractères spéciaux
parseString :: Parser SExpr
parseString = do
    _ <- char '"'
    content <- many (try escapedChar <|> nonescape)
    _ <- char '"'
    Tok.whiteSpace lexer
    return $ SString (concat content)
  where
    escapedChar = do
        _ <- char '\\'
        c <- oneOf "\\\"nrt"
        return $ case c of
            'n' -> "\\n"
            'r' -> "\\r"
            't' -> "\\t"
            _   -> ['\\', c]
    nonescape = do
        c <- noneOf "\""
        return [c]

-- | Parser pour les symboles avec gestion des opérateurs
parseSymbol :: Parser SExpr
parseSymbol = do
    name <- ((:) <$> symbolStart <*> many symbolLetter)
    Tok.whiteSpace lexer
    -- Si c'est un opérateur connu, on le traite comme tel
    if name `elem` operators
        then return $ SSymbol name
        else return $ SSymbol name
  where
    operators = ["+", "-", "*", "div", "<", "=", ">", "!="]

-- | Parser pour les listes vides
parseEmptyList :: Parser SExpr
parseEmptyList = do
    _ <- string "()"
    return $ SList []

-- | Parser pour les expressions quotées
parseQuote :: Parser SExpr
parseQuote = do
    _ <- char '\''
    expr <- try parseEmptyList <|> parseSExpr
    return $ SList [SSymbol "quote", expr]

-- | Parser pour les formes spéciales
parseSpecialForm :: Parser SExpr
parseSpecialForm = parens $ do
    keyword <- Tok.lexeme lexer $ choice [
        string "define",
        string "lambda",
        string "if",
        string "quote",
        string "list"
        ]
    args <- many parseSExpr
    return $ SList (SSymbol keyword : args)

-- | Parser pour les appels de fonction
parseFunctionCall :: Parser SExpr
parseFunctionCall = parens $ do
    func <- parseAtom
    args <- many parseSExpr
    return $ SList (func : args)

-- | Parser pour les listes
parseSList :: Parser SExpr
parseSList = try parseEmptyList 
         <|> try parseSpecialForm 
         <|> parseFunctionCall

-- | Parser pour les atomes avec priorité correcte
parseAtom :: Parser SExpr
parseAtom = choice [
    try parseNumber,    -- Essayer d'abord les nombres
    try parseBoolean,   -- Puis les booléens
    try parseString,    -- Puis les chaînes
    parseSymbol         -- Enfin les symboles (incluant les opérateurs)
    ]

-- | Parser principal pour une expression
parseSExpr :: Parser SExpr
parseSExpr = do
    Tok.whiteSpace lexer
    expr <- choice [
        try parseQuote,
        try parseSList,
        parseAtom
        ]
    Tok.whiteSpace lexer
    return expr

-- | Parser pour un programme complet
parseProgram :: String -> Either ParseError [SExpr]
parseProgram = parse (many parseSExpr <* eof) ""

-- | Conversion des S-expressions en expressions
sexprToExpr :: SExpr -> Either String Expr
sexprToExpr (SInt n) = Right $ Number n
sexprToExpr (SBool b) = Right $ Boolean b
sexprToExpr (SString s) = Right $ StringLiteral s
sexprToExpr (SSymbol s) = Right $ Symbol s
sexprToExpr (SList []) = Right $ List []
sexprToExpr (SList [SSymbol "quote", expr]) = case expr of
    SList [] -> Right $ QuotedList []  -- Cas spécial pour la liste vide
    SList xs -> QuotedList <$> mapM sexprToExpr xs
    _ -> Quote <$> sexprToExpr expr
sexprToExpr (SList (SSymbol "define" : rest)) = case rest of
    [SSymbol var, val] -> Define var <$> sexprToExpr val
    [SList (SSymbol name : params), body] -> do
        paramNames <- mapM extractSymbol params
        bodyExpr <- sexprToExpr body
        Right $ Define name (Lambda paramNames bodyExpr)
    _ -> Left "Invalid define syntax"
sexprToExpr (SList [SSymbol "lambda", SList params, body]) = do
    paramNames <- mapM extractSymbol params
    bodyExpr <- sexprToExpr body
    Right $ Lambda paramNames bodyExpr
sexprToExpr (SList [SSymbol "if", cond, thenExpr, elseExpr]) = do
    c <- sexprToExpr cond
    t <- sexprToExpr thenExpr
    e <- sexprToExpr elseExpr
    Right $ If c t e
sexprToExpr (SList (func : args)) = do
    funcExpr <- sexprToExpr func
    argExprs <- mapM sexprToExpr args
    Right $ Call funcExpr argExprs
sexprToExpr expr = Left $ "Invalid expression: " ++ show expr

-- | Extraction des symboles
extractSymbol :: SExpr -> Either String String
extractSymbol (SSymbol s) = Right s
extractSymbol _ = Left "Expected symbol"

-- | Parser pour une expression complète
parseExpr :: String -> Either ParseError SExpr
parseExpr = parse (Tok.whiteSpace lexer *> parseSExpr <* eof) ""


