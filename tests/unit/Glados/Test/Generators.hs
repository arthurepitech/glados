-- | Random programs and data for the property tests.
module Glados.Test.Generators
  ( genDatum,
    genProgramTree,
    genRunnableProgram,
    genFiniteDouble,
  )
where

import Data.List qualified as List
import Glados.Lang.Position (noPos)
import Glados.Lang.Syntax
import Glados.Lisp.Datum (Datum (..))
import Test.QuickCheck

-- | S-expressions the reader can read back: symbols that look like no number, strings with
-- escapes, proper and dotted lists.
genDatum :: Int -> Gen Datum
genDatum depth =
  frequency
    [ (3, DInt <$> arbitrary),
      (1, DBool <$> arbitrary),
      (3, DSymbol <$> genSymbol),
      (2, DString <$> listOf (elements (['a' .. 'z'] <> " \n\t\"\\()é;#"))),
      (if depth > 0 then 3 else 0, DList <$> resize 4 (listOf (genDatum (depth - 1))) <*> pure Nothing),
      (if depth > 0 then 1 else 0, DList <$> resize 3 (listOf1 (genDatum (depth - 1))) <*> (Just <$> atom))
    ]
  where
    atom = oneof [DInt <$> arbitrary, DSymbol <$> genSymbol, DBool <$> arbitrary]

genSymbol :: Gen String
genSymbol = do
  first <- elements (['a' .. 'z'] <> "!$%&*/:<=>?^_~")
  rest <- resize 6 (listOf (elements (['a' .. 'z'] <> ['0' .. '9'] <> "!$%&*/:<=>?^_~+-.@")))
  pure (first : rest)

genFiniteDouble :: Gen Double
genFiniteDouble =
  oneof
    [ (\n d -> fromInteger n / fromInteger (max 1 d)) <$> arbitrary <*> arbitrary,
      arbitrary `suchThat` (\d -> not (isNaN d || isInfinite d)),
      elements [0, 1.5e-7, 1e16, 2.5e300, 123456789.125, 0.1]
    ]

names :: [Name]
names = ["a", "b", "c", "x", "y", "total", "items"]

-- | Two user operators, declared in the program, for the parser and the pretty printer.
userOperators :: [(Name, Assoc, Int)]
userOperators = [("<+>", AssocLeft, 6), ("++", AssocRight, 5), ("|>", AssocLeft, 1), ("<=>", AssocNone, 4)]

-- | A syntax tree as the parser builds it (positions cleared): no negative literals, no empty
-- block, operators of the program declared before use.
genProgramTree :: Gen Program
genProgramTree = do
  body <- resize 6 (listOf1 (genStatement 2))
  pure ([SFixity noPos assoc precedence [op] | (op, assoc, precedence) <- userOperators] <> body)

genStatement :: Int -> Gen Stmt
genStatement depth =
  frequency
    [ (3, SExpr <$> genExpr 3),
      (3, SAssign noPos <$> elements names <*> genExpr 3),
      (1, SAssignIndex noPos <$> elements names <*> genExpr 2 <*> genExpr 2),
      (if depth > 0 then 2 else 0, SIf noPos <$> genExpr 2 <*> block <*> oneof [pure [], block, (: []) <$> genIf]),
      (if depth > 0 then 1 else 0, SWhile noPos <$> genExpr 2 <*> block),
      (if depth > 0 then 1 else 0, SFor noPos <$> elements names <*> genExpr 2 <*> block),
      (if depth > 0 then 1 else 0, SDef noPos <$> elements ["f", "g"] <*> genParams <*> functionBody),
      (if depth > 0 then 1 else 0, (\(op, _, _) -> SDef noPos op ["l", "r"]) <$> elements userOperators <*> functionBody),
      (1, pure SPass)
    ]
  where
    block = resize 3 (listOf1 (genStatement (depth - 1)))
    functionBody = resize 3 (listOf1 (oneof [genStatement (depth - 1), SReturn noPos <$> oneof [pure Nothing, Just <$> genExpr 2]]))
    genIf = SIf noPos <$> genExpr 2 <*> block <*> pure []
    genParams = sublistOf ["p", "q", "r"]

genExpr :: Int -> Gen Expr
genExpr depth
  | depth <= 0 = genAtom
  | otherwise =
      frequency
        [ (4, genAtom),
          (3, EBinary noPos <$> elements binOps <*> sub <*> sub),
          (1, EUnary noPos <$> elements [Neg, Not] <*> sub),
          (1, EAnd noPos <$> sub <*> sub),
          (1, EOr noPos <$> sub <*> sub),
          (1, ECond noPos <$> sub <*> sub <*> sub),
          (1, ELambda noPos <$> sublistOf ["u", "v"] <*> sub),
          (2, ECall noPos <$> oneof [EVar noPos <$> elements ["f", "print", "len"], sub] <*> resize 3 (listOf sub)),
          (2, (\(op, _, _) l r -> ECall noPos (EVar noPos op) [l, r]) <$> elements userOperators <*> sub <*> sub),
          (1, EList noPos <$> resize 3 (listOf sub)),
          (1, EIndex noPos <$> sub <*> sub),
          (1, ESlice noPos <$> sub <*> oneof [pure Nothing, Just <$> sub] <*> oneof [pure Nothing, Just <$> sub]),
          (1, EVar noPos <$> elements ["+", "<+>", "//"])
        ]
  where
    sub = genExpr (depth - 1)

genAtom :: Gen Expr
genAtom =
  oneof
    [ ELit noPos . LInt . abs <$> arbitrary,
      ELit noPos . LFloat . abs <$> genFiniteDouble,
      ELit noPos . LStr <$> resize 5 (listOf (elements ("ab \"\\\n\tz" :: String))),
      ELit noPos . LBool <$> arbitrary,
      pure (ELit noPos LNone),
      EVar noPos <$> elements names
    ]

-- | A program that ends: functions defined before their calls and never recursive except one
-- bounded countdown, @for@ loops over short ranges, @while@ loops on a counter of their own.
-- It may still fail at run time (a type error, a division by zero): the interpreter and the
-- machine must then fail the same way.
genRunnableProgram :: Gen String
genRunnableProgram = do
  functionCount <- choose (0, 3 :: Int)
  functions <- mapM genFunction [0 .. functionCount - 1]
  let callable = ["h" <> show i | i <- [0 .. functionCount - 1]]
  topLevel <- resize 8 (listOf1 (runnableStatement callable ["x", "y", "z"] 2))
  pure (unlines (countdown <> concat functions <> concat topLevel))
  where
    countdown =
      [ "def down(n):",
        "    if n <= 0:",
        "        return 0",
        "    return n + down(n - 1)"
      ]
    genFunction i = do
      let callable = ["h" <> show j | j <- [0 .. i - 1]]
          vars = ["p", "q", "x"]
      body <- resize 4 (listOf1 (runnableStatement callable vars 1))
      result <- runnableExpr callable vars 2
      pure (["def h" <> show i <> "(p, q):", "    x = 1"] <> indent (concat body) <> ["    return " <> result])

indent :: [String] -> [String]
indent = map ("    " <>)

-- | A statement, as lines; nested loops count with counters of their own.
runnableStatement :: [Name] -> [Name] -> Int -> Gen [String]
runnableStatement callable vars depth =
  frequency
    [ (4, (\v e -> [v <> " = " <> e]) <$> elements vars <*> expr),
      (3, (\es -> ["print(" <> List.intercalate ", " es <> ")"]) <$> resize 3 (listOf expr)),
      (1, (\v i e -> [v <> " = [1, 2, 3]", v <> "[" <> i <> "] = " <> e]) <$> elements vars <*> elements ["0", "1", "-1", "5"] <*> runnableExpr callable vars 1),
      (if depth > 0 then 2 else 0, conditional),
      (if depth > 0 then 1 else 0, forLoop),
      (if depth > 0 then 1 else 0, whileLoop)
    ]
  where
    expr = runnableExpr callable vars 2
    body = concat <$> resize 2 (listOf1 (runnableStatement callable vars (depth - 1)))
    conditional = do
      test <- expr
      consequent <- body
      alternative <- oneof [pure [], body]
      pure ((("if " <> test <> ":") : indent consequent) <> (if null alternative then [] else "else:" : indent alternative))
    forLoop = do
      n <- choose (0, 4 :: Int)
      b <- body
      pure (("for k in range(" <> show n <> "):") : indent b)
    whileLoop = do
      n <- choose (0, 3 :: Int)
      b <- body
      let counter = "w" <> show depth
      pure ([counter <> " = 0", "while " <> counter <> " < " <> show n <> ":"] <> indent (b <> [counter <> " += 1"]))

runnableExpr :: [Name] -> [Name] -> Int -> Gen String
runnableExpr callable vars depth
  | depth <= 0 = atom
  | otherwise =
      frequency
        [ (4, atom),
          (3, (\a op b -> "(" <> a <> " " <> op <> " " <> b <> ")") <$> sub <*> elements ["+", "-", "*", "/", "//", "%", "**", "==", "!=", "<", "<=", ">", ">="] <*> sub),
          (1, (\a -> "(-" <> a <> ")") <$> sub),
          (1, (\a -> "(not " <> a <> ")") <$> sub),
          (1, (\a op b -> "(" <> a <> " " <> op <> " " <> b <> ")") <$> sub <*> elements ["and", "or"] <*> sub),
          (1, (\a c b -> "(" <> a <> " if " <> c <> " else " <> b <> ")") <$> sub <*> sub <*> sub),
          (if null callable then 0 else 2, (\f a b -> f <> "(" <> a <> ", " <> b <> ")") <$> elements callable <*> sub <*> sub),
          (1, (\n -> "down(" <> show n <> ")") <$> choose (0, 30 :: Int)),
          (1, (\xs -> "[" <> List.intercalate ", " xs <> "]") <$> resize 3 (listOf sub)),
          (1, (\i -> "[1, \"two\", 3.5][" <> i <> "]") <$> elements ["0", "1", "2", "3", "-1"]),
          (1, (\f a -> f <> "(" <> a <> ")") <$> elements ["len", "str", "abs", "int", "float"] <*> sub),
          (1, (\a -> "(lambda u: u * 2)(" <> a <> ")") <$> sub),
          (1, (\a b -> "[" <> a <> ", " <> b <> "][1:]") <$> sub <*> sub)
        ]
  where
    sub = runnableExpr callable vars (depth - 1)
    atom =
      oneof
        [ show <$> choose (0, 20 :: Integer),
          elements ["0.5", "2.0", "1e3", "\"a\"", "\"bc\"", "True", "False", "None", "[]"],
          elements vars
        ]
