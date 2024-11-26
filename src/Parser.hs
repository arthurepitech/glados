module Parser (parseExpr, parseProgram, sexprToExpr) where

import Text.Parsec
import Text.Parsec.String (Parser)
import qualified Text.Parsec.Token as Tok
import Text.Parsec.Language (emptyDef)
import Types

lexer :: Tok.TokenParser ()
lexer = Tok.makeTokenParser style
  where
    ops = ["+", "-", "*", "div", "mod", "<", "eq?"]
    names = ["define", "lambda", "if", "quote", "car", "cdr", "cons", "null?", "append", "length"]
    style = emptyDef {
      Tok.commentLine = ";",
      Tok.reservedOpNames = ops,
      Tok.reservedNames = names,
      Tok.identStart = letter <|> oneOf "+-*/<=>?!#'",
      Tok.identLetter = alphaNum <|> oneOf "+-*/<=>?!_#'"
    }

integer :: Parser Integer
integer = Tok.integer lexer

symbol :: Parser String
symbol = Tok.identifier lexer

reserved :: String -> Parser ()
reserved = Tok.reserved lexer

reservedOp :: String -> Parser ()
reservedOp = Tok.reservedOp lexer

parens :: Parser a -> Parser a
parens = Tok.parens lexer

parseQuoted :: Parser SExpr
parseQuoted = do
    char '\''
    expr <- parseSExpr
    return $ SList [SSymbol "quote", expr]

parseSExpr :: Parser SExpr
parseSExpr = try parseBoolean
         <|> try parseQuoted
         <|> try parseSList
         <|> try parseNumber
         <|> try parseString
         <|> try parseOperator
         <|> parseSymbol

parseAtom :: Parser SExpr
parseAtom = try parseBoolean
        <|> try parseNumber
        <|> try parseString
        <|> parseSymbol

parseNumber :: Parser SExpr
parseNumber = SInt <$> integer

parseBoolean :: Parser SExpr
parseBoolean = do
    char '#'
    val <- oneOf "tf"
    spaces
    return $ SBool (val == 't')

parseSymbol :: Parser SExpr
parseSymbol = do
    s <- (try (reserved "define" >> return "define")
      <|> try (reserved "lambda" >> return "lambda")
      <|> try (reserved "if" >> return "if")
      <|> try (symbol))
    return $ SSymbol s

parseSList :: Parser SExpr
parseSList = parens $ do
    contents <- many parseSExpr
    return $ SList contents

parseExpr :: String -> Either ParseError SExpr
parseExpr = parse (parseSExpr <* eof) ""

parseProgram :: String -> Either ParseError [SExpr]
parseProgram = parse (whiteSpace *> many (parseSExpr <* many (oneOf " \t\n;") <* many (char ';' *> many (noneOf "\n") *> char '\n')) <* eof) ""
  where
    whiteSpace = many (oneOf " \t\n" <|> (char ';' *> many (noneOf "\n") *> char '\n'))

sexprToExpr :: SExpr -> Either String Expr
sexprToExpr (SInt n) = Right $ Number n
sexprToExpr (SBool b) = Right $ Boolean b
sexprToExpr (SSymbol s) = Right $ Symbol s
sexprToExpr (SList []) = Right $ List []
sexprToExpr (SList [SSymbol "quote", expr]) = Right $ Quote expr
sexprToExpr (SList (SSymbol "define" : rest)) = case rest of
    [SSymbol var, val] -> Define var <$> sexprToExpr val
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
sexprToExpr (SList (func : args)) = do
    funcExpr <- sexprToExpr func
    argExprs <- mapM sexprToExpr args
    Right $ Call funcExpr argExprs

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