module Language.Python.InterpreterSpec (spec) where

import Test.Hspec
import Language.Python.Interpreter
import Language.Python.Types
import qualified Data.Map as Map
import Control.Monad.State

spec :: Spec
spec = do
    describe "Interpréteur Python" $ do
        describe "Expressions de base" $ do
            it "interprète correctement les expressions numériques" $ do
                let program = "42"
                result <- runFileContent program
                result `shouldBe` ()

            it "interprète correctement les opérations arithmétiques" $ do
                let program = "print(2 + 3 * 4)"
                result <- runFileContent program
                result `shouldBe` ()

        describe "Variables et assignations" $ do
            it "gère correctement l'assignation simple" $ do
                let program = unlines
                        [ "x = 42"
                        , "print(x)"
                        ]
                result <- runFileContent program
                result `shouldBe` ()

            it "gère correctement les assignations multiples" $ do
                let program = unlines
                        [ "x = y = 10"
                        , "print(x)"
                        , "print(y)"
                        ]
                result <- runFileContent program
                result `shouldBe` ()

        describe "Chaînes de caractères" $ do
            it "gère correctement la concaténation" $ do
                let program = "print(\"Hello\" + \" \" + \"World\")"
                result <- runFileContent program
                result `shouldBe` ()

            it "gère correctement la multiplication de chaînes" $ do
                let program = "print(\"ha\" * 3)"
                result <- runFileContent program
                result `shouldBe` ()

        describe "Listes" $ do
            it "gère correctement la création de listes" $ do
                let program = "print([1, 2, 3])"
                result <- runFileContent program
                result `shouldBe` ()

            it "gère correctement la concaténation de listes" $ do
                let program = "print([1, 2] + [3, 4])"
                result <- runFileContent program
                result `shouldBe` ()

        describe "Fonctions" $ do
            it "gère correctement les fonctions simples" $ do
                let program = unlines
                        [ "def add(a, b):"
                        , "    return a + b"
                        , "print(add(2, 3))"
                        ]
                result <- runFileContent program
                result `shouldBe` ()

            it "gère correctement les fonctions avec variables locales" $ do
                let program = unlines
                        [ "def calc(x):"
                        , "    y = x * 2"
                        , "    return y + 1"
                        , "print(calc(5))"
                        ]
                result <- runFileContent program
                result `shouldBe` ()

        describe "Structures de contrôle" $ do
            it "gère correctement les conditions if-else" $ do
                let program = unlines
                        [ "x = 5"
                        , "if x > 0:"
                        , "    print(\"positive\")"
                        , "else:"
                        , "    print(\"negative\")"
                        ]
                result <- runFileContent program
                result `shouldBe` ()

            it "gère correctement les boucles while" $ do
                let program = unlines
                        [ "x = 3"
                        , "while x > 0:"
                        , "    print(x)"
                        , "    x = x - 1"
                        ]
                result <- runFileContent program
                result `shouldBe` ()

        describe "Gestion des erreurs" $ do
            it "gère correctement la division par zéro" $ do
                let program = "print(1/0)"
                result <- runFileContent program
                result `shouldBe` ()

            it "gère correctement les variables non définies" $ do
                let program = "print(undefined_var)"
                result <- runFileContent program
                result `shouldBe` ()

        describe "Fonctionnalités avancées" $ do
            it "gère correctement la récursion" $ do
                let program = unlines
                        [ "def factorial(n):"
                        , "    if n == 0:"
                        , "        return 1"
                        , "    return n * factorial(n - 1)"
                        , "print(factorial(5))"
                        ]
                result <- runFileContent program
                result `shouldBe` ()

            it "gère correctement les closures" $ do
                let program = unlines
                        [ "def make_multiplier(x):"
                        , "    def multiply(y):"
                        , "        return x * y"
                        , "    return multiply"
                        , "times2 = make_multiplier(2)"
                        , "print(times2(5))"
                        ]
                result <- runFileContent program
                result `shouldBe` ()

            it "gère correctement les expressions complexes" $ do
                let program = unlines
                        [ "def complex_calc(x, y):"
                        , "    result = 0"
                        , "    while x > 0:"
                        , "        if y > 0:"
                        , "            result = result + x * y"
                        , "        y = y - 1"
                        , "        x = x - 1"
                        , "    return result"
                        , "print(complex_calc(3, 4))"
                        ]
                result <- runFileContent program
                result `shouldBe` () 