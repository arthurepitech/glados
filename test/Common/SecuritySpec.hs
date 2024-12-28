module Common.SecuritySpec (spec) where

import Common.Types
import Control.Monad.Except
import Control.Monad.Reader
import Interpreter.Environment (initializeEnv)
import Interpreter.Evaluator (eval)
import Test.Hspec

runSecurityTest :: Eval Value -> IO (Either TypeError Value)
runSecurityTest evalExpr = do
    env <- initializeEnv eval
    let ctx = EvalContext env 0
    runExceptT $ runReaderT evalExpr ctx
spec :: Spec
spec = do
  describe "Language Security and Robustness" $ do
    describe "Type Safety" $ do
      it "prevents addition of non-numbers" $ do
        result <- runSecurityTest $ eval (Call (Symbol "+") [Boolean True, Number 42])
        result `shouldBe` Left (TypeMismatch "Integer" "Boolean")

      it "prevents division by zero" $ do
        result <- runSecurityTest $ eval (Call (Symbol "div") [Number 10, Number 0])
        result `shouldBe` Left DivisionByZero

      it "prevents modulo by zero" $ do
        result <- runSecurityTest $ eval (Call (Symbol "mod") [Number 10, Number 0])
        result `shouldBe` Left DivisionByZero

      it "prevents multiplication of non-numbers" $ do
        result <- runSecurityTest $ eval (Call (Symbol "*") [Number 10, Boolean True])
        result `shouldBe` Left (TypeMismatch "Integer" "Boolean")

      it "prevents subtraction of non-numbers" $ do
        result <- runSecurityTest $ eval (Call (Symbol "-") [Number 10, StringLiteral "test"])
        result `shouldBe` Left (TypeMismatch "Integer" "String")

      it "prevents modulo with non-numbers" $ do
        result <- runSecurityTest $ eval (Call (Symbol "mod") [Number 10, Boolean True])
        result `shouldBe` Left (TypeMismatch "Integer" "Boolean")

      it "prevents negative modulo" $ do
        result <- runSecurityTest $ eval (Call (Symbol "mod") [Number (-10), Number 3])
        result `shouldBe` Left (InvalidArguments "Negative modulo not allowed")

    describe "Function Safety" $ do
      it "checks argument count for primitives" $ do
        result <- runSecurityTest $ eval (Call (Symbol "+") [Number 1])
        result `shouldBe` Left (InvalidArguments "Wrong number of arguments")

      it "checks argument count for user functions" $ do
        result <- runSecurityTest $ eval (Call (Lambda ["x", "y"] (Symbol "x")) [Number 1])
        result `shouldBe` Left (InvalidArguments "Wrong number of arguments")

      it "prevents calling non-functions" $ do
        result <- runSecurityTest $ eval (Call (Number 42) [Number 1])
        result `shouldBe` Left (NotAFunction "Integer")

      it "checks too many arguments for user functions" $ do
        result <- runSecurityTest $ eval (Call (Lambda ["x"] (Symbol "x")) [Number 1, Number 2])
        result `shouldBe` Left (InvalidArguments "Wrong number of arguments")

      it "prevents calling undefined functions" $ do
        result <- runSecurityTest $ eval (Call (Symbol "undefined-func") [Number 1])
        result `shouldBe` Left (UnboundVariable "undefined-func")

    describe "List Safety" $ do
      it "prevents car on empty list" $ do
        result <- runSecurityTest $ eval (Call (Symbol "car") [QuotedList []])
        result `shouldBe` Left EmptyList

      it "prevents car on non-list" $ do
        result <- runSecurityTest $ eval (Call (Symbol "car") [Number 42])
        result `shouldBe` Left (TypeMismatch "List" "Integer")

      it "prevents cdr on empty list" $ do
        result <- runSecurityTest $ eval (Call (Symbol "cdr") [QuotedList []])
        result `shouldBe` Left EmptyList

      it "prevents cdr on non-list" $ do
        result <- runSecurityTest $ eval (Call (Symbol "cdr") [Boolean True])
        result `shouldBe` Left (TypeMismatch "List" "Boolean")

      it "prevents cons with invalid arguments" $ do
        result <- runSecurityTest $ eval (Call (Symbol "cons") [])
        result `shouldBe` Left (InvalidArguments "Wrong number of arguments")

      it "prevents append with non-list second argument" $ do
        result <- runSecurityTest $ eval (Call (Symbol "append") [QuotedList [Number 1], Number 42])
        result `shouldBe` Left (TypeMismatch "List" "Integer")

      it "prevents length on non-list" $ do
        result <- runSecurityTest $ eval (Call (Symbol "length") [Number 42])
        result `shouldBe` Left (TypeMismatch "List" "Integer")

      it "prevents list operations on circular lists" $ do
        let expr = Call (Symbol "length") 
                  [QuotedList [Symbol "x"]]
        result <- runSecurityTest $ eval expr
        result `shouldBe` Left (Default "Circular list detected")

    describe "Boolean Operations Safety" $ do
      it "prevents and with non-boolean values" $ do
        result <- runSecurityTest $ eval (Call (Symbol "and") [Boolean True, Number 1])
        result `shouldBe` Left (TypeMismatch "Boolean" "Integer")

      it "prevents or with non-boolean values" $ do
        result <- runSecurityTest $ eval (Call (Symbol "or") [Number 0, Boolean False])
        result `shouldBe` Left (TypeMismatch "Boolean" "Integer")

      it "prevents not with non-boolean value" $ do
        result <- runSecurityTest $ eval (Call (Symbol "not") [Number 42])
        result `shouldBe` Left (TypeMismatch "Boolean" "Integer")

    describe "Comparison Safety" $ do
      it "prevents comparing incompatible types with <" $ do
        result <- runSecurityTest $ eval (Call (Symbol "<") [Number 42, Boolean True])
        result `shouldBe` Left (TypeMismatch "Integer" "Boolean")

      it "prevents comparing incompatible types with =" $ do
        result <- runSecurityTest $ eval (Call (Symbol "=") [StringLiteral "test", Number 42])
        result `shouldBe` Left (TypeMismatch "String" "Integer")

      it "prevents comparing incompatible types with >" $ do
        result <- runSecurityTest $ eval (Call (Symbol ">") [Boolean True, Number 10])
        result `shouldBe` Left (TypeMismatch "Boolean" "Integer")

      it "prevents comparing incompatible types with <=" $ do
        result <- runSecurityTest $ eval (Call (Symbol "<=") [StringLiteral "abc", Number 5])
        result `shouldBe` Left (TypeMismatch "String" "Integer")

    describe "String Operations Safety" $ do
      it "prevents string-append with non-string values" $ do
        result <- runSecurityTest $ eval (Call (Symbol "string-append") [StringLiteral "hello", Number 42])
        result `shouldBe` Left (TypeMismatch "String" "Integer")

      it "prevents string-length with non-string value" $ do
        result <- runSecurityTest $ eval (Call (Symbol "string-length") [Number 42])
        result `shouldBe` Left (TypeMismatch "String" "Integer")

      it "prevents string operations on empty strings" $ do
        result <- runSecurityTest $ eval (Call (Symbol "string-length") [StringLiteral ""])
        result `shouldBe` Right (IntVal 0)

      it "prevents string-append with too many arguments" $ do
        result <- runSecurityTest $ eval (Call (Symbol "string-append") [StringLiteral "a", StringLiteral "b", StringLiteral "c"])
        result `shouldBe` Left (InvalidArguments "Too many arguments for string-append")

    describe "Symbol Safety" $ do
      it "prevents symbol? with non-symbol values" $ do
        result <- runSecurityTest $ eval (Call (Symbol "symbol?") [Number 42])
        result `shouldBe` Right (BoolVal False)

      it "prevents symbol operations on undefined symbols" $ do
        result <- runSecurityTest $ eval (Call (Symbol "undefined-symbol") [])
        result `shouldBe` Left (UnboundVariable "undefined-symbol")

    describe "Memory Safety" $ do
      it "prevents stack overflow with deep recursion" $ do
        let deepRecursion = Call (Symbol "fact") [Number 100000]
        result <- runSecurityTest $ eval deepRecursion
        result `shouldBe` Left (Default "Stack overflow")

    describe "Input Validation" $ do
      it "validates string input length" $ do
        let longString = StringLiteral (replicate 1000000 'a')
        result <- runSecurityTest $ eval longString
        case result of
          Left (InvalidArguments _) -> return ()
          _ -> expectationFailure "Expected string length validation error"

    describe "Comparison Operations Safety" $ do
      it "handles diff operator with different types" $ do
        result <- runSecurityTest $ eval (Call (Symbol "!=") [Number 42, Boolean True])
        result `shouldBe` Right (BoolVal True)

      it "handles diff operator with same values" $ do
        result <- runSecurityTest $ eval (Call (Symbol "!=") [Number 42, Number 42])
        result `shouldBe` Right (BoolVal False)

      it "handles diff operator with strings" $ do
        result <- runSecurityTest $ eval (Call (Symbol "!=") [StringLiteral "hello", StringLiteral "world"])
        result `shouldBe` Right (BoolVal True)

      it "prevents diff operator with wrong number of arguments" $ do
        result <- runSecurityTest $ eval (Call (Symbol "!=") [Number 42])
        result `shouldBe` Left (InvalidArguments "Invalid arguments to !=")

    describe "Error Handling Safety" $ do
      it "handles nested errors correctly" $ do
        let expr = Call (Symbol "div") [
              Call (Symbol "+") [Number 1, Boolean True],
              Number 2
              ]
        result <- runSecurityTest $ eval expr
        result `shouldBe` Left (TypeMismatch "Integer" "Boolean")

      it "prevents infinite recursion" $ do
        let expr = Define "loop" (Lambda ["x"] 
              (Call (Symbol "loop") [Symbol "x"]))
        let call = Call (Symbol "loop") [Number 1]
        result <- runSecurityTest $ do
          _ <- eval expr
          eval call
        result `shouldBe` Left (Default "Maximum recursion depth exceeded")

    describe "Environment Safety" $ do
      it "prevents modifying primitives" $ do
        result <- runSecurityTest $ eval (Define "+" (Lambda ["x"] (Symbol "x")))
        case result of
          Left (InvalidArguments _) -> return ()
          _ -> expectationFailure "Expected error when trying to redefine primitive"

      it "maintains lexical scoping" $ do
        let expr = Call 
              (Lambda ["x"] 
                (Call (Lambda ["x"] (Symbol "x")) [Number 2])
              ) 
              [Number 1]
        result <- runSecurityTest $ eval expr
        result `shouldBe` Right (IntVal 2)

    describe "Type Coercion Safety" $ do
      it "prevents implicit type coercion" $ do
        result <- runSecurityTest $ eval (Call (Symbol "+") [Number 1, StringLiteral "2"])
        result `shouldBe` Left (TypeMismatch "Integer" "String")

      it "prevents boolean to number coercion" $ do
        result <- runSecurityTest $ eval (Call (Symbol "*") [Number 2, Boolean True])
        result `shouldBe` Left (TypeMismatch "Integer" "Boolean")

    describe "Advanced Security Features" $ do
      it "prevents stack overflow in mutual recursion" $ do
        let evenDef = Define "even?" (Lambda ["n"]
              (If (Call (Symbol "eq?") [Symbol "n", Number 0])
                  (Boolean True)
                  (Call (Symbol "odd?") [Call (Symbol "-") [Symbol "n", Number 1]])))
        let oddDef = Define "odd?" (Lambda ["n"]
              (If (Call (Symbol "eq?") [Symbol "n", Number 0])
                  (Boolean False)
                  (Call (Symbol "even?") [Call (Symbol "-") [Symbol "n", Number 1]])))
        let call = Call (Symbol "even?") [Number 1000000]
        result <- runSecurityTest $ do
          _ <- eval evenDef
          _ <- eval oddDef
          eval call
        result `shouldBe` Left (Default "Maximum recursion depth exceeded")

      describe "Memory Safety" $ do
        it "prevents excessive list allocation" $ do
          let expr = Call (Symbol "make-list") [Number 1000000, Number 1]
          result <- runSecurityTest $ eval expr
          result `shouldBe` Left (Default "Memory limit exceeded")

        it "prevents circular data structures" $ do
          let expr = Call (Symbol "set-car!") 
                [QuotedList [Number 1], QuotedList [Number 1]]
          result <- runSecurityTest $ eval expr
          result `shouldBe` Left (InvalidArguments "Mutation not allowed")

      describe "Scope Safety" $ do
        it "maintains proper lexical scoping in complex cases" $ do
          let expr = Call 
                (Lambda ["x"] 
                  (Call (Lambda ["x"] 
                    (Call (Lambda ["y"] (Symbol "x")) 
                    [Number 3]))
                  [Number 2]))
                [Number 1]
          result <- runSecurityTest $ eval expr
          result `shouldBe` Right (IntVal 2)

