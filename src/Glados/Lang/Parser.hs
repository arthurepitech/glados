-- | The parser of part 2, written by hand: recursive descent over the tokens, and precedence
-- climbing for infix operators.
--
-- Fixity declarations apply to the whole program, wherever they are written, as in Haskell: a
-- first pass over the tokens collects them, with the operators the program defines, before
-- any expression is parsed.
module Glados.Lang.Parser
  ( parseProgram,
    parseTokens,
    parseExpression,
  )
where

import Control.Monad (unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT, asks, runReaderT)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, gets, put, state)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Glados.Lang.Fixity
import Glados.Lang.Lexer (tokenize)
import Glados.Lang.Position (LangError (..), Pos (..), Stage (..))
import Glados.Lang.Syntax
import Glados.Lang.Token (Located (..), Token (..), describeToken)

-- | What the first pass learnt: declared fixities, and every operator the program defines or
-- declares.
data Env = Env
  { envFixities :: !FixityTable,
    envOperators :: !(Set String)
  }

type Parser = ReaderT Env (StateT [Located] (Either LangError))

runParser :: Parser a -> Env -> [Located] -> Either LangError a
runParser p env = evalStateT (runReaderT p env)

parseProgram :: String -> Either LangError Program
parseProgram source = tokenize source >>= parseTokens

parseTokens :: [Located] -> Either LangError Program
parseTokens tokens = do
  env <- firstPass tokens
  runParser statements env tokens

-- | One expression alone, with the built-in operators only.
parseExpression :: String -> Either LangError Expr
parseExpression source = do
  tokens <- tokenize source
  runParser (expression <* skipNewlines <* expectToken TEnd "the end of the expression") (Env Map.empty Set.empty) tokens
  where
    skipNewlines =
      peek >>= \case
        Located _ TNewline -> advance >> skipNewlines
        _ -> pure ()

failAt :: Pos -> String -> Parser a
failAt pos message = lift (lift (Left (LangError SyntaxStage pos message)))

peek :: Parser Located
peek = lift $ gets $ \case
  t : _ -> t
  [] -> Located (Pos 1 1) TEnd

advance :: Parser Located
advance = lift $ state $ \case
  t : rest -> (t, rest)
  [] -> (Located (Pos 1 1) TEnd, [])

-- | The next token, which must be this one.
expectToken :: Token -> String -> Parser Pos
expectToken token what = do
  Located pos found <- advance
  if found == token then pure pos else unexpected pos found what

unexpected :: Pos -> Token -> String -> Parser a
unexpected pos found what = failAt pos ("expected " <> what <> ", found " <> describeToken found)

expectKeyword :: String -> Parser Pos
expectKeyword word = expectToken (TKeyword word) word

expectName :: String -> Parser (Pos, Name)
expectName what =
  advance >>= \case
    Located pos (TName name) -> pure (pos, name)
    Located pos found -> unexpected pos found what

-- | The first pass: fixity declarations and @def (op)@, checked.
firstPass :: [Located] -> Either LangError Env
firstPass = go (Env Map.empty Set.empty)
  where
    go env tokens = case tokens of
      Located _ (TKeyword word) : Located pos (TInt precedence) : rest
        | Just assoc <- lookup word fixityKeywords -> do
            when (precedence < 0 || precedence > 9) (failure pos "a precedence goes from 0 to 9")
            let (ops, after) = operatorList rest
            env' <- foldlM (declare assoc (fromInteger precedence)) env ops
            go env' after
      Located _ (TKeyword "def") : Located _ TLParen : Located pos (TOperator op) : Located _ TRParen : rest -> do
        when (isBuiltinOperator op) (failure pos ("the built-in operator " <> op <> " cannot be redefined"))
        go env {envOperators = Set.insert op (envOperators env)} rest
      _ : rest -> go env rest
      [] -> Right env
    operatorList tokens = case tokens of
      Located pos (TOperator op) : Located _ TComma : rest -> let (ops, after) = operatorList rest in ((pos, op) : ops, after)
      Located pos (TOperator op) : rest -> ([(pos, op)], rest)
      _ -> ([], tokens)
    declare assoc precedence env (pos, op)
      | isBuiltinOperator op = failure pos ("the priority of the built-in operator " <> op <> " cannot change")
      | Map.member op (envFixities env) = failure pos ("the fixity of " <> op <> " is declared twice")
      | otherwise =
          Right
            env
              { envFixities = Map.insert op (Fixity assoc precedence) (envFixities env),
                envOperators = Set.insert op (envOperators env)
              }
    failure pos message = Left (LangError SyntaxStage pos message)
    foldlM f z = List.foldl' (\acc x -> acc >>= (`f` x)) (Right z)

fixityKeywords :: [(String, Assoc)]
fixityKeywords = [("infixl", AssocLeft), ("infixr", AssocRight), ("infix", AssocNone)]

-- | Statements up to the end of the program.
statements :: Parser [Stmt]
statements =
  peek >>= \case
    Located _ TEnd -> pure []
    _ -> (:) <$> statement <*> statements

statement :: Parser Stmt
statement =
  peek >>= \case
    Located pos (TKeyword "def") -> advance >> definition pos
    Located pos (TKeyword "if") -> advance >> conditional pos
    Located pos (TKeyword "while") -> advance >> (SWhile pos <$> expression <*> (colon >> block))
    Located pos (TKeyword "for") -> advance >> loop pos
    Located pos (TKeyword word) | Just assoc <- lookup word fixityKeywords -> advance >> fixity pos assoc <* endOfLine
    Located pos TIndent -> failAt pos "unexpected indentation"
    Located pos TDedent -> failAt pos "unexpected end of block"
    _ -> simpleStatement <* endOfLine

endOfLine :: Parser ()
endOfLine = void (expectToken TNewline "the end of the line")

colon :: Parser ()
colon = void (expectToken TColon ":")

-- | After a colon: statements indented on the next lines, or one simple statement.
block :: Parser [Stmt]
block =
  peek >>= \case
    Located _ TNewline -> do
      _ <- advance
      _ <- expectToken TIndent "an indented block"
      first <- statement
      rest <- untilDedent
      pure (first : rest)
    _ -> (: []) <$> simpleStatement <* endOfLine
  where
    untilDedent =
      peek >>= \case
        Located _ TDedent -> [] <$ advance
        Located _ TEnd -> pure []
        _ -> (:) <$> statement <*> untilDedent

definition :: Pos -> Parser Stmt
definition pos = do
  (namePos, name, isOperator) <-
    advance >>= \case
      Located p (TName name) -> pure (p, name, False)
      Located _ TLParen ->
        advance >>= \case
          Located p (TOperator op) -> (p, op, True) <$ expectToken TRParen ")"
          Located p found -> unexpected p found "an operator"
      Located p found -> unexpected p found "the name of the function"
  _ <- expectToken TLParen "("
  params <- parameters TRParen ")"
  when (isOperator && length params /= 2) (failAt namePos ("the operator " <> name <> " must take two parameters"))
  colon
  SDef pos name params <$> block

-- | Distinct names separated by commas, up to the closing token.
parameters :: Token -> String -> Parser [Name]
parameters closing what = go []
  where
    go seen =
      peek >>= \case
        Located _ token | token == closing && null seen -> [] <$ advance
        _ -> do
          (pos, name) <- expectName "a parameter name"
          when (name `elem` seen) (failAt pos ("the parameter " <> name <> " appears twice"))
          advance >>= \case
            Located _ TComma -> (name :) <$> go (name : seen)
            Located _ token | token == closing -> pure [name]
            Located p found -> unexpected p found (", or " <> what)

conditional :: Pos -> Parser Stmt
conditional pos = do
  test <- expression
  colon
  consequent <- block
  SIf pos test consequent <$> alternative
  where
    alternative =
      peek >>= \case
        Located p (TKeyword "elif") -> advance >> (: []) <$> conditional p
        Located _ (TKeyword "else") -> advance >> colon >> block
        _ -> pure []

loop :: Pos -> Parser Stmt
loop pos = do
  (_, name) <- expectName "the name of the loop variable"
  _ <- expectKeyword "in"
  iterable <- expression
  colon
  SFor pos name iterable <$> block

fixity :: Pos -> Assoc -> Parser Stmt
fixity pos assoc =
  advance >>= \case
    Located _ (TInt precedence) -> SFixity pos assoc (fromInteger precedence) <$> operators
    Located p found -> unexpected p found "a precedence from 0 to 9"
  where
    operators =
      advance >>= \case
        Located _ (TOperator op) ->
          peek >>= \case
            Located _ TComma -> advance >> (op :) <$> operators
            _ -> pure [op]
        Located p found -> unexpected p found "an operator"

simpleStatement :: Parser Stmt
simpleStatement =
  peek >>= \case
    Located _ (TKeyword "pass") -> SPass <$ advance
    Located pos (TKeyword "break") -> SBreak pos <$ advance
    Located pos (TKeyword "continue") -> SContinue pos <$ advance
    Located pos (TKeyword "return") -> do
      _ <- advance
      peek >>= \case
        Located _ TNewline -> pure (SReturn pos Nothing)
        _ -> SReturn pos . Just <$> expression
    _ -> do
      target <- expression
      peek >>= \case
        Located _ TAssign -> advance >> expression >>= assignment target
        Located opPos (TAugmented op) -> do
          _ <- advance
          value <- expression
          case lookup op [(binOpSymbol b, b) | b <- binOps] of
            Just binOp -> assignment target (EBinary opPos binOp target value)
            Nothing -> failAt opPos ("unknown operator " <> op <> "=")
        _ -> pure (SExpr target)

-- | @name = value@ or @name[index] = value@.
assignment :: Expr -> Expr -> Parser Stmt
assignment target value = case target of
  EVar pos name
    | isName name -> pure (SAssign pos name value)
    | otherwise -> failAt pos ("the operator " <> name <> " is defined with def (" <> name <> ")(a, b), not assigned")
  EIndex pos (EVar _ name) index | isName name -> pure (SAssignIndex pos name index value)
  _ -> failAt (exprPos target) "only a name or an element of a list can be assigned"
  where
    isName name = case name of
      c : _ -> c == '_' || c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z']
      [] -> False

expression :: Parser Expr
expression =
  peek >>= \case
    Located pos (TKeyword "lambda") -> do
      _ <- advance
      params <- parameters TColon ":"
      ELambda pos params <$> expression
    _ -> do
      e <- operatorExpression 0 Nothing
      peek >>= \case
        Located pos (TKeyword "if") -> do
          _ <- advance
          test <- operatorExpression 0 Nothing
          _ <- expectKeyword "else"
          ECond pos test e <$> expression
        _ -> pure e

-- | Operators of at least this precedence. The context is the operator whose right operand
-- this is, when it groups to the right: an operator of the same precedence that follows must
-- also group to the right.
operatorExpression :: Int -> Maybe (String, Fixity) -> Parser Expr
operatorExpression lowest context = prefix lowest >>= climb context
  where
    climb previous lhs =
      peek >>= \case
        Located pos token | Just op <- binaryOperator token -> do
          fixityOp@(Fixity assoc precedence) <- operatorFixity pos op
          if precedence < lowest
            then pure lhs
            else do
              checkGrouping pos previous (op, fixityOp)
              _ <- advance
              rhs <- operatorExpression (if assoc == AssocRight then precedence else precedence + 1) (Just (op, fixityOp))
              climb (Just (op, fixityOp)) (applyOperator pos op lhs rhs)
        _ -> pure lhs

checkGrouping :: Pos -> Maybe (String, Fixity) -> (String, Fixity) -> Parser ()
checkGrouping pos previous (op, Fixity assoc precedence) = case previous of
  Just (before, Fixity assocBefore precedenceBefore)
    | precedenceBefore == precedence && (assoc /= assocBefore || assoc == AssocNone) ->
        failAt pos $
          if assoc == AssocNone && assocBefore == AssocNone
            then before <> " and " <> op <> " do not chain: add parentheses"
            else "cannot mix " <> before <> " and " <> op <> " without parentheses: they have the same precedence and group differently"
  _ -> pure ()

binaryOperator :: Token -> Maybe String
binaryOperator token = case token of
  TOperator op -> Just op
  TKeyword "and" -> Just "and"
  TKeyword "or" -> Just "or"
  _ -> Nothing

operatorFixity :: Pos -> String -> Parser Fixity
operatorFixity pos op = case builtinFixity op of
  Just f -> pure f
  Nothing -> do
    known <- asks (Set.member op . envOperators)
    unless known (failAt pos (unknownOperator op))
    asks ((`lookupFixity` op) . envFixities)

-- | An unknown operator; when it is a known one with a minus glued to it (@x==-1@), the
-- message says that operators are read greedily.
unknownOperator :: String -> String
unknownOperator op = case reverse op of
  '-' : before
    | reverse before `elem` ("=" : builtinOperators) -> "unknown operator " <> op <> ": operators are read greedily, so separate them with spaces"
  _ -> "unknown operator " <> op <> ": define it with def (" <> op <> ")(a, b)"

applyOperator :: Pos -> String -> Expr -> Expr -> Expr
applyOperator pos op lhs rhs = case op of
  "and" -> EAnd pos lhs rhs
  "or" -> EOr pos lhs rhs
  _ -> case lookup op [(binOpSymbol b, b) | b <- binOps] of
    Just binOp -> EBinary pos binOp lhs rhs
    Nothing -> ECall pos (EVar pos op) [lhs, rhs]

-- | A unary minus or @not@ applies to the operators that bind tighter than it, and to at least
-- as much as the operator before it.
prefix :: Int -> Parser Expr
prefix lowest =
  peek >>= \case
    Located pos (TOperator "-") -> advance >> EUnary pos Neg <$> operatorExpression (max negationPrecedence lowest) Nothing
    Located pos (TKeyword "not") -> advance >> EUnary pos Not <$> operatorExpression (max notPrecedence lowest) Nothing
    _ -> postfix

-- | An atom followed by calls and subscripts.
postfix :: Parser Expr
postfix = atom >>= go
  where
    go e =
      peek >>= \case
        Located pos TLParen -> advance >> (ECall pos e <$> arguments) >>= go
        Located pos TLBracket -> advance >> subscript pos e >>= go
        _ -> pure e

arguments :: Parser [Expr]
arguments = separated TRParen ")"

-- | Expressions separated by commas up to the closing token, a trailing comma allowed.
separated :: Token -> String -> Parser [Expr]
separated closing what =
  peek >>= \case
    Located _ token | token == closing -> [] <$ advance
    _ -> do
      e <- expression
      advance >>= \case
        Located _ TComma -> (e :) <$> separated closing what
        Located _ token | token == closing -> pure [e]
        Located p found -> unexpected p found (", or " <> what)

-- | @[index]@ or a slice @[lower:upper]@, either bound optional.
subscript :: Pos -> Expr -> Parser Expr
subscript pos e = do
  lower <-
    peek >>= \case
      Located _ TColon -> pure Nothing
      _ -> Just <$> expression
  peek >>= \case
    Located _ TColon -> do
      _ <- advance
      upper <-
        peek >>= \case
          Located _ TRBracket -> pure Nothing
          _ -> Just <$> expression
      _ <- expectToken TRBracket "]"
      pure (ESlice pos e lower upper)
    _ -> case lower of
      Just index -> EIndex pos e index <$ expectToken TRBracket "]"
      Nothing -> peek >>= \t -> unexpected (locPos t) (locToken t) "an index"

atom :: Parser Expr
atom =
  advance >>= \case
    Located pos (TInt n) -> pure (ELit pos (LInt n))
    Located pos (TFloat d) -> pure (ELit pos (LFloat d))
    Located pos (TString s) -> pure (ELit pos (LStr s))
    Located pos (TKeyword "True") -> pure (ELit pos (LBool True))
    Located pos (TKeyword "False") -> pure (ELit pos (LBool False))
    Located pos (TKeyword "None") -> pure (ELit pos LNone)
    Located pos (TName name) -> pure (EVar pos name)
    Located pos TLBracket -> EList pos <$> separated TRBracket "]"
    Located pos TLParen -> parenthesised pos
    Located pos found -> unexpected pos found "an expression"
  where
    parenthesised pos = do
      known <- asks envOperators
      tokens <- lift get
      case tokens of
        Located opPos (TOperator op) : Located _ TRParen : rest
          | isBuiltinOperator op || Set.member op known -> EVar pos op <$ lift (put rest)
          | otherwise -> failAt opPos (unknownOperator op)
        _ -> expression <* expectToken TRParen ")"
