-- | Source text from a syntax tree: four spaces per block, operators with spaces around them,
-- and parentheses only where the fixities need them. Parsing what it prints gives back the
-- same tree, which the tests check on generated programs.
module Glados.Lang.Pretty
  ( prettyProgram,
    prettyExpr,
    floatLiteral,
    quoteString,
  )
where

import Data.Char (intToDigit)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Glados.Lang.Fixity
import Glados.Lang.Lexer (isOperatorChar)
import Glados.Lang.Syntax
import Numeric (floatToDigits)

prettyProgram :: Program -> String
prettyProgram program = unlines (concatMap (statement (declared program) 0) program)

-- | One expression with the built-in fixities.
prettyExpr :: Expr -> String
prettyExpr = expr Map.empty lowest

declared :: Program -> FixityTable
declared program = Map.fromList [(op, Fixity assoc precedence) | SFixity _ assoc precedence ops <- program, op <- ops]

statement :: FixityTable -> Int -> Stmt -> [String]
statement table depth s = case s of
  SExpr e -> line (expr table lowest e)
  SAssign _ name e -> line (name <> " = " <> expr table lowest e)
  SAssignIndex _ name index e -> line (name <> "[" <> expr table lowest index <> "] = " <> expr table lowest e)
  SIf _ test consequent alternative -> conditional "if" test consequent alternative
  SWhile _ test body -> header ("while " <> expr table lowest test) body
  SFor _ name iterable body -> header ("for " <> name <> " in " <> expr table lowest iterable) body
  SDef _ name params body ->
    let shown = if isOperatorName name then "(" <> name <> ")" else name
     in header ("def " <> shown <> "(" <> List.intercalate ", " params <> ")") body
  SReturn _ Nothing -> line "return"
  SReturn _ (Just e) -> line ("return " <> expr table lowest e)
  SPass -> line "pass"
  SBreak _ -> line "break"
  SContinue _ -> line "continue"
  SFixity _ assoc precedence ops -> line (fixityKeyword assoc <> " " <> show precedence <> " " <> List.intercalate ", " ops)
  where
    indent = replicate (4 * depth) ' '
    line text = [indent <> text]
    header text body = (indent <> text <> ":") : concatMap (statement table (depth + 1)) body
    conditional keyword test consequent alternative =
      header (keyword <> " " <> expr table lowest test) consequent <> case alternative of
        [] -> []
        [SIf _ test' consequent' alternative'] -> conditional "elif" test' consequent' alternative'
        _ -> header "else" alternative
    fixityKeyword assoc = case assoc of
      AssocLeft -> "infixl"
      AssocRight -> "infixr"
      AssocNone -> "infix"

-- | How tightly an expression holds together: lambdas least, then conditionals, operators by
-- precedence, prefix operators, and atoms and postfix forms most.
lambdaLevel, conditionalLevel, lowest, atomLevel :: Int
lambdaLevel = -2
conditionalLevel = -1
lowest = lambdaLevel
atomLevel = 10

-- | An expression in a place that needs at least this level, parenthesised otherwise.
expr :: FixityTable -> Int -> Expr -> String
expr table required e
  | level < required = "(" <> shown <> ")"
  | otherwise = shown
  where
    (level, shown) = render table e

render :: FixityTable -> Expr -> (Int, String)
render table e = case e of
  ELit _ literal -> (atomLevel, renderLiteral literal)
  EVar _ name
    | isOperatorName name -> (atomLevel, "(" <> name <> ")")
    | otherwise -> (atomLevel, name)
  EList _ items -> (atomLevel, "[" <> List.intercalate ", " (map (expr table lowest) items) <> "]")
  ECall _ (EVar _ op) [lhs, rhs] | isOperatorName op && not (isBuiltinOperator op) -> infixed op lhs rhs
  ECall _ callee args -> (atomLevel, expr table atomLevel callee <> "(" <> List.intercalate ", " (map (expr table lowest) args) <> ")")
  EIndex _ base index -> (atomLevel, expr table atomLevel base <> "[" <> expr table lowest index <> "]")
  ESlice _ base lower upper ->
    (atomLevel, expr table atomLevel base <> "[" <> maybe "" (expr table lowest) lower <> ":" <> maybe "" (expr table lowest) upper <> "]")
  EUnary _ Neg operand -> prefixed "-" negationPrecedence operand
  EUnary _ Not operand -> prefixed "not " notPrecedence operand
  EBinary _ op lhs rhs -> infixed (binOpSymbol op) lhs rhs
  EAnd _ lhs rhs -> infixed "and" lhs rhs
  EOr _ lhs rhs -> infixed "or" lhs rhs
  ECond _ test consequent alternative ->
    (conditionalLevel, expr table 0 consequent <> " if " <> expr table 0 test <> " else " <> expr table lowest alternative)
  ELambda _ params body -> (lambdaLevel, "lambda" <> (if null params then "" else " " <> List.intercalate ", " params) <> ": " <> expr table lowest body)
  where
    infixed op lhs rhs =
      let fixity@(Fixity assoc precedence) = lookupFixity table op
          side child grouping =
            let (childLevel, _) = render table child
                clash = childLevel == precedence && conflicts fixity child
                need = if assoc == grouping then precedence else precedence + 1
             in if clash then "(" <> snd (render table child) <> ")" else expr table need child
       in (precedence, side lhs AssocLeft <> " " <> op <> " " <> side rhs AssocRight)
    prefixed symbol precedence operand =
      let inner = case operand of
            EUnary _ Neg _ | symbol == "-" -> "(" <> snd (render table operand) <> ")"
            _ -> expr table precedence operand
       in (precedence, symbol <> inner)
    conflicts (Fixity assoc _) child = case operatorOf child of
      Just other -> let Fixity otherAssoc _ = lookupFixity table other in otherAssoc /= assoc || assoc == AssocNone
      Nothing -> False
    operatorOf child = case child of
      EBinary _ op _ _ -> Just (binOpSymbol op)
      EAnd {} -> Just "and"
      EOr {} -> Just "or"
      ECall _ (EVar _ op) [_, _] | isOperatorName op && not (isBuiltinOperator op) -> Just op
      _ -> Nothing

isOperatorName :: Name -> Bool
isOperatorName name = not (null name) && all isOperatorChar name

renderLiteral :: Literal -> String
renderLiteral literal = case literal of
  LInt n
    | n < 0 -> "(" <> show n <> ")"
    | otherwise -> show n
  LFloat d -> floatLiteral d
  LStr s -> quoteString s
  LBool True -> "True"
  LBool False -> "False"
  LNone -> "None"

-- | A float as Python's @repr@ writes it: the shortest digits that read back as the same
-- number, in positional notation from 1e-4 to 1e16 and in scientific notation outside.
floatLiteral :: Double -> String
floatLiteral d
  | isNaN d = "nan"
  | isInfinite d = if d > 0 then "inf" else "-inf"
  | d < 0 || isNegativeZero d = '-' : floatLiteral (negate d)
  | d == 0 = "0.0"
  | otherwise =
      let (digits, exponent10) = floatToDigits 10 d
          shown = map intToDigit digits
          scientificExponent = exponent10 - 1
       in if scientificExponent < -4 || scientificExponent >= 16
            then scientific shown scientificExponent
            else positional shown exponent10
  where
    positional shown e
      | e <= 0 = "0." <> replicate (negate e) '0' <> shown
      | e >= length shown = shown <> replicate (e - length shown) '0' <> ".0"
      | otherwise = take e shown <> "." <> drop e shown
    scientific shown e =
      let mantissa = case shown of
            [single] -> [single]
            first : rest -> first : '.' : rest
            [] -> "0"
          sign = if e < 0 then "-" else "+"
          magnitude = show (abs e)
       in mantissa <> "e" <> sign <> (if length magnitude < 2 then '0' : magnitude else magnitude)

-- | A string literal in double quotes, read back as the same string by the lexer.
quoteString :: String -> String
quoteString s = "\"" <> concatMap escape s <> "\""
  where
    escape c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\t' -> "\\t"
      '\r' -> "\\r"
      '\0' -> "\\0"
      _ -> [c]
