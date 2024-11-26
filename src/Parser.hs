module Parser (parseExpr, parseProgram, sexprToExpr) where

import Text.Parsec
import Text.Parsec.String (Parser)
import qualified Text.Parsec.Token as Tok
import Text.Parsec.Language (emptyDef)
import Types

lexer :: Tok.TokenParser ()
lexer = Tok.makeTokenParser style
  where
    style = emptyDef {
      Tok.commentLine = ";",
      Tok.identStart = symbolStart,
      Tok.identLetter = symbolLetter,
      Tok.opStart = symbolStart,
      Tok.opLetter = symbolLetter,
      Tok.reservedNames = [],
      Tok.reservedOpNames = []
    }

symbolStart :: Parser Char
symbolStart = letter <|> oneOf "+-*/<=>?!_#$%&~^"

symbolLetter :: Parser Char
symbolLetter = alphaNum <|> oneOf "+-*/<=>?!_#$%&~^"

reservedOp :: String -> Parser ()
reservedOp = Tok.reservedOp lexer

parens :: Parser a -> Parser a
parens = Tok.parens lexer

integer :: Parser Integer
integer = do
    sign <- optionMaybe (oneOf "+-")
    num <- Tok.natural lexer
    return $ case sign of
               Just '-' -> - (fromInteger num)
               _        -> fromInteger num

parseNumber :: Parser SExpr
parseNumber = SInt <$> integer

parseBoolean :: Parser SExpr
parseBoolean = do
    _ <- char '#'
    b <- oneOf "tf"
    return $ SBool (b == 't')

parseString :: Parser SExpr
parseString = do
  char '"'
  content <- many (noneOf "\"")
  char '"'
  return $ SString content

parseSymbol :: Parser SExpr
parseSymbol = SSymbol <$> (Tok.lexeme lexer $ many1 symbolChar)

symbolChar :: Parser Char
symbolChar = symbolStart <|> symbolLetter

parseQuote :: Parser SExpr
parseQuote = do
  char '\''
  expr <- parseSExpr
  return $ SList [SSymbol "quote", expr]

parseSExpr :: Parser SExpr
parseSExpr = Tok.whiteSpace lexer *> (parseQuote <|> parseAtom <|> parseSList)

parseAtom :: Parser SExpr
parseAtom = try parseNumber
         <|> try parseBoolean
         <|> try parseString
         <|> parseSymbol

parseSList :: Parser SExpr
parseSList = parens $ do
    exprs <- many parseSExpr
    return $ case exprs of
        [] -> SList []
        (SSymbol "quote" : rest) -> SList (SSymbol "quote" : rest)
        xs -> SList xs

-- Top-level parsers
parseExpr :: String -> Either ParseError SExpr
parseExpr = parse (Tok.whiteSpace lexer *> parseSExpr <* eof) ""

parseProgram :: String -> Either ParseError [SExpr]
parseProgram = parse (Tok.whiteSpace lexer *> many parseSExpr <* eof) ""

sexprToExpr :: SExpr -> Either String Expr
sexprToExpr (SInt n) = Right $ Number n
sexprToExpr (SBool b) = Right $ Boolean b
sexprToExpr (SString s) = Right $ StringLiteral s
sexprToExpr (SSymbol s) = Right $ Symbol s
sexprToExpr (SList []) = Right $ List []
sexprToExpr (SList [SSymbol "quote", expr]) = case expr of
    SList xs -> do
        quotedExprs <- mapM sexprToExpr xs
        Right $ QuotedList quotedExprs
    _ -> Quote <$> sexprToExpr expr
sexprToExpr (SList (SSymbol "define" : rest)) = case rest of
    [SSymbol var, val] -> Define var <$> sexprToExpr val
    [SList (SSymbol funcName : params), body] -> do
        paramNames <- mapM extractSymbol params
        bodyExpr <- sexprToExpr body
        Right $ Define funcName (Lambda paramNames bodyExpr)
    _ -> Left "Invalid define syntax"
sexprToExpr (SList (SSymbol "if" : rest)) = case rest of
    [cond, thenExpr, elseExpr] -> do
        c <- sexprToExpr cond
        t <- sexprToExpr thenExpr
        e <- sexprToExpr elseExpr
        Right $ If c t e
    _ -> Left "Invalid if syntax"
sexprToExpr (SList (SSymbol "lambda" : SList params : body : [])) = do
    paramNames <- mapM extractSymbol params
    bodyExpr <- sexprToExpr body
    Right $ Lambda paramNames bodyExpr
sexprToExpr (SList exprs) = do
    exprList <- mapM sexprToExpr exprs
    case exprList of
        [] -> Left "Empty list is not a valid expression"
        (func : args) -> Right $ Call func args
sexprToExpr _ = Left "Invalid expression"

extractSymbol :: SExpr -> Either String String
extractSymbol (SSymbol s) = Right s
extractSymbol _ = Left "Expected symbol"

parseOperator :: Parser SExpr
parseOperator = do
    op <- (try (reservedOp "+" >> return "+")
       <|> try (reservedOp "-" >> return "-")
       <|> try (reservedOp "*" >> return "*")
       <|> try (reservedOp "div" >> return "div")
       <|> try (reservedOp "mod" >> return "mod")
       <|> try (reservedOp "<" >> return "<")
       <|> try (reservedOp "eq?" >> return "eq?")
       <|> try (reserved "car" >> return "car")
       <|> try (reserved "cdr" >> return "cdr")
       <|> try (reserved "cons" >> return "cons")
       <|> try (reserved "null?" >> return "null?")
       <|> try (reserved "append" >> return "append")
       <|> try (reserved "length" >> return "length"))
    return $ SSymbol op

parseString :: Parser SExpr
parseString = do
    char '"'
    s <- many (noneOf "\"")
    char '"'
    return $ SSymbol s