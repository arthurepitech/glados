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
    names = ["define", "lambda", "if", "#t", "#f"]
    style = emptyDef {
      Tok.commentLine = ";",
      Tok.reservedOpNames = ops,
      Tok.reservedNames = names,
      Tok.identStart = letter <|> oneOf "+-*/<=>?!#",
      Tok.identLetter = alphaNum <|> oneOf "+-*/<=>?!_#"
    }

integer :: Parser Integer
integer = Tok.integer lexer

symbol :: Parser String
symbol = Tok.identifier lexer

reserved :: String -> Parser ()
reserved = Tok.reserved lexer

parens :: Parser a -> Parser a
parens = Tok.parens lexer

parseSExpr :: Parser SExpr
parseSExpr = parseAtom <|> parseSList

parseAtom :: Parser SExpr
parseAtom = try parseNumber
         <|> try parseBoolean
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
      <|> symbol)
    return $ SSymbol s

parseSList :: Parser SExpr
parseSList = parens $ do
    contents <- many parseSExpr
    return $ SList contents

parseExpr :: String -> Either ParseError SExpr
parseExpr = parse (parseSExpr <* eof) ""

parseProgram :: String -> Either ParseError [SExpr]
parseProgram = parse (many parseSExpr <* eof) ""

sexprToExpr :: SExpr -> Either String Expr
sexprToExpr (SInt n) = Right $ Number n
sexprToExpr (SBool b) = Right $ Boolean b
sexprToExpr (SSymbol s) = Right $ Symbol s
sexprToExpr (SList []) = Left "Empty list is not a valid expression"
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
