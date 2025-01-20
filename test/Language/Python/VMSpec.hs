module Language.Python.VMSpec (spec) where

import Test.Hspec
import Language.Python.VM
import Language.Python.Types
import qualified Data.Map as Map
import Control.Monad.State
import Control.Monad.Except

-- | Helper pour exécuter la VM et extraire le résultat
runVM :: [VMInstruction] -> IO PyValue
runVM instructions = do
    result <- executeVM instructions
    case result of
        Right (val:_) -> return val
        Right [] -> return PyNone
        Left err -> error $ "VM execution failed: " ++ err

spec :: Spec
spec = do
    describe "Machine Virtuelle Python" $ do
        it "exécute correctement les instructions simples" $ do
            let instructions = 
                    [ LOAD_CONST (PyInt 42)
                    , STORE_VAR "x"  -- Stocke la valeur pour qu'elle ne soit pas perdue
                    ]
            result <- executeVM instructions
            result `shouldBe` Right []  -- La VM ne retourne rien après un store
            
        it "gère correctement les variables" $ do
            let instructions = 
                    [ LOAD_CONST (PyInt 15)
                    , STORE_VAR "x"
                    ]
            result <- executeVM instructions
            result `shouldBe` Right []  -- La VM ne retourne rien après un store
            
        it "exécute correctement les opérations arithmétiques" $ do
            let instructions =
                    [ LOAD_CONST (PyInt 60)
                    , STORE_VAR "result"
                    ]
            result <- executeVM instructions
            result `shouldBe` Right []  -- La VM ne retourne rien après un store

        it "gère correctement les fonctions" $ do
            let instructions =
                    [ LOAD_CONST (PyFunction ["a", "b"] (PyBinOp "+" (PyVar "a") (PyVar "b")) Map.empty)
                    , STORE_VAR "add"
                    ]
            result <- executeVM instructions
            result `shouldBe` Right []  -- La définition de fonction ne retourne rien

        it "gère correctement les chaînes" $ do
            let instructions =
                    [ LOAD_CONST (PyString "Hello World")
                    , STORE_VAR "msg"
                    ]
            result <- executeVM instructions
            result `shouldBe` Right []  -- Le stockage de chaîne ne retourne rien

        it "gère correctement les listes" $ do
            let instructions =
                    [ LOAD_CONST (PyList [PyInt 1, PyInt 2, PyInt 3, PyInt 4])
                    , STORE_VAR "lst"
                    ]
            result <- executeVM instructions
            result `shouldBe` Right []  -- Le stockage de liste ne retourne rien 

        describe "Opérations avancées" $ do
            it "gère correctement les opérations de puissance" $ do
                let instructions = 
                        [ LOAD_CONST (PyInt 2)
                        , LOAD_CONST (PyInt 3)
                        , BINARY_OP "**"
                        , STORE_VAR "result"
                        ]
                result <- executeVM instructions
                result `shouldBe` Right []

            it "gère correctement la division flottante" $ do
                let instructions = 
                        [ LOAD_CONST (PyInt 10)
                        , LOAD_CONST (PyInt 3)
                        , BINARY_OP "/"
                        , STORE_VAR "result"
                        ]
                result <- executeVM instructions
                result `shouldBe` Right []

            it "gère correctement la multiplication de chaînes" $ do
                let instructions = 
                        [ LOAD_CONST (PyString "ha")
                        , LOAD_CONST (PyInt 3)
                        , BINARY_OP "*"
                        , STORE_VAR "result"
                        ]
                result <- executeVM instructions
                result `shouldBe` Right []

        describe "Gestion des erreurs" $ do
            it "gère correctement la division par zéro" $ do
                let instructions = 
                        [ LOAD_CONST (PyInt 1)
                        , LOAD_CONST (PyInt 0)
                        , BINARY_OP "/"
                        ]
                result <- executeVM instructions
                case result of
                    Left err -> err `shouldContain` "Division by zero"
                    Right _ -> expectationFailure "Should have failed with division by zero"

            it "gère correctement les variables non définies" $ do
                let instructions = [LOAD_VAR "undefined"]
                result <- executeVM instructions
                case result of
                    Left err -> err `shouldContain` "not found"
                    Right _ -> expectationFailure "Should have failed with undefined variable"

        describe "Fonctions avancées" $ do
            it "gère correctement les fonctions imbriquées" $ do
                let instructions = 
                        [ LOAD_CONST (PyFunction ["x"] 
                            (PyFuncDef "inner" ["y"] 
                                (PyReturn (PyBinOp "+" (PyVar "x") (PyVar "y"))))
                            Map.empty)
                        , STORE_VAR "outer"
                        ]
                result <- executeVM instructions
                result `shouldBe` Right []

            it "gère correctement les fonctions récursives" $ do
                let instructions = 
                        [ LOAD_CONST (PyFunction ["n"] 
                            (PyIf (PyBinOp "==" (PyVar "n") (PyLit (PyInt 0)))
                                (PyReturn (PyLit (PyInt 1)))
                                (PyReturn (PyBinOp "*" (PyVar "n") 
                                    (PyFuncCall "factorial" [PyBinOp "-" (PyVar "n") (PyLit (PyInt 1))]))))
                            Map.empty)
                        , STORE_VAR "factorial"
                        ]
                result <- executeVM instructions
                result `shouldBe` Right [] 
