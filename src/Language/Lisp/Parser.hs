module Language.Lisp.Parser
    ( parseLisp
    , parseExpr
    , parseProgram
    ) where

import Text.ParserCombinators.Parsec hiding (newline)
import Control.Monad (void)
import Language.Lisp.Types

-- Espaces et commentaires
whitespace :: Parser ()
whitespace = void $ many1 $ oneOf " \t\r"  -- Au moins un espace

lineEnd :: Parser ()
lineEnd = void $ char '\n'

-- Gestion des commentaires Lisp (commence par ; jusqu'à la fin de la ligne)
comment :: Parser ()
comment = do
    _ <- char ';'
    _ <- many (noneOf "\n")  -- Consomme tout jusqu'à la fin de la ligne
    optional lineEnd         -- Fin de ligne optionnelle (pour le dernier commentaire)
    return ()

-- Ignore les espaces, commentaires et retours à la ligne
skipSpaces :: Parser ()
skipSpaces = skipMany (try whitespace <|> try comment <|> try lineEnd)

-- Parsers de base
symbol :: Parser Char
symbol = oneOf "!$%&|*+-/:<=>?@^_~#"

parseAtom :: Parser LispVal
parseAtom = do
    first <- letter <|> symbol
    rest <- many (letter <|> digit <|> symbol)
    let atom = first:rest
    return $ case atom of
        "#t" -> LBool True
        "#f" -> LBool False
        _ -> LAtom atom

parseNumber :: Parser LispVal
parseNumber = do
    digits <- many1 digit
    return $ LNumber (read digits)

parseString :: Parser LispVal
parseString = do
    _ <- char '"'
    x <- many (noneOf "\"")
    _ <- char '"'
    return $ LString x

parseList :: Parser LispVal
parseList = do
    _ <- char '('
    skipSpaces
    list <- sepEndBy parseExpr skipSpaces
    _ <- char ')'
    return $ LList list

parseQuoted :: Parser LispVal
parseQuoted = do
    _ <- char '\''
    x <- parseExpr
    return $ LList [LAtom "quote", x]

-- Parser principal
parseExpr :: Parser LispVal
parseExpr = do
    skipSpaces  -- Ignore les espaces et commentaires avant l'expression
    x <- try parseAtom
        <|> try parseString
        <|> try parseNumber
        <|> try parseQuoted
        <|> parseList
    skipSpaces  -- Ignore les espaces et commentaires après l'expression
    return x

-- Parse un programme complet (plusieurs expressions)
parseProgram :: Parser [LispVal]
parseProgram = do
    skipSpaces  -- Ignore les espaces et commentaires au début
    exprs <- sepEndBy parseExpr skipSpaces
    skipSpaces  -- Ignore les espaces et commentaires à la fin
    eof
    return exprs

-- Interface publique
parseLisp :: String -> Either ParseError [LispVal]
parseLisp = parse parseProgram "lisp"