module Language.Python.CompilerSpec (spec) where

import Test.Hspec
import Language.Python.Compiler
import Language.Python.Types
import Language.Python.VM.Types
import qualified Data.Map as Map

spec :: Spec
spec = do
    describe "Compilateur Python" $ do
        it "compile correctement les expressions arithmétiques" $ do
            let input = "15 * 4"
            case compilePython input of
                Right instructions -> 
                    instructions `shouldBe` [LOAD_CONST (PyInt 60)]
                Left err -> expectationFailure $ "Compilation failed: " ++ err
                
        it "compile correctement les fonctions" $ do
            let input = unlines
                    [ "def add(a, b):"
                    , "    return a + b"
                    ]
            case compilePython input of
                Right instructions -> 
                    instructions `shouldMatchList` 
                        [ LOAD_CONST (PyFunction ["a", "b"] 
                            (PyReturn (PyBinOp "+" (PyVar "a") (PyVar "b"))) 
                            Map.empty)
                        , STORE_VAR "add"
                        ]
                Left err -> expectationFailure $ "Compilation failed: " ++ err

        it "compile correctement les opérations sur les chaînes" $ do
            let input = "\"Hello\" + \" \" + \"World\""
            case compilePython input of
                Right instructions ->
                    instructions `shouldBe`
                        [ LOAD_CONST (PyString "Hello ")
                        , LOAD_CONST (PyString "World")
                        , BINARY_OP "+"
                        ]
                Left err -> expectationFailure $ "Compilation failed: " ++ err

        it "compile correctement les opérations sur les listes" $ do
            let input = "[1, 2] + [3, 4]"
            case compilePython input of
                Right instructions ->
                    instructions `shouldBe`
                        [ LOAD_CONST (PyList [PyInt 1, PyInt 2, PyInt 3, PyInt 4])
                        ]
                Left err -> expectationFailure $ "Compilation failed: " ++ err

        it "compile correctement les expressions simples" $ do
            let input = "42"
            case compilePython input of
                Right instructions -> 
                    instructions `shouldBe` [LOAD_CONST (PyInt 42)]
                Left err -> expectationFailure $ "Compilation failed: " ++ err
                
        it "compile correctement les assignations" $ do
            let input = "x = 42"
            case compilePython input of
                Right instructions -> 
                    instructions `shouldBe` 
                        [ LOAD_CONST (PyInt 42)
                        , STORE_VAR "x"
                        ]
                Left err -> expectationFailure $ "Compilation failed: " ++ err

        describe "Optimisations" $ do
            it "optimise les expressions constantes" $ do
                let input = "x = 2 + 3 * 4"
                case compilePython input of
                    Right instructions -> 
                        instructions `shouldBe` 
                            [ LOAD_CONST (PyInt 2)
                            , LOAD_CONST (PyInt 12)
                            , BINARY_OP "+"
                            , STORE_VAR "x"
                            ]
                    Left err -> expectationFailure $ "Compilation failed: " ++ err
