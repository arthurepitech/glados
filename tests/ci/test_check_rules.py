"""The parts of ci/check_rules.py that judge: run with python3 -m unittest discover tests/ci."""

import importlib.util
import sys
import unittest
from pathlib import Path

SPEC = importlib.util.spec_from_file_location("check_rules", Path(__file__).resolve().parents[2] / "ci" / "check_rules.py")
assert SPEC is not None and SPEC.loader is not None
check_rules = importlib.util.module_from_spec(SPEC)
sys.modules["check_rules"] = check_rules
SPEC.loader.exec_module(check_rules)


class ParsingPackages(unittest.TestCase):
    def test_refuses_parsing_libraries_by_name_and_by_family(self) -> None:
        for name in ["parsec", "megaparsec", "attoparsec", "Earley", "happy", "alex", "regex-tdfa", "parser-combinators", "trifecta", "attoparsec-aeson"]:
            self.assertTrue(check_rules.is_parsing_package(name), name)

    def test_accepts_the_boot_packages_of_the_closure(self) -> None:
        for name in ["base", "containers", "bytestring", "array", "transformers", "filepath", "template-haskell", "pretty", "ghc-boot-th", "os-string"]:
            self.assertFalse(check_rules.is_parsing_package(name), name)


class SourceScan(unittest.TestCase):
    def scan(self, source: str) -> list[str]:
        return [f"{f.line}: {f.what}" for f in check_rules.scan_source("x.hs", source)]

    def test_finds_imports_of_parsing_modules_base_included(self) -> None:
        source = "module X where\nimport Text.ParserCombinators.ReadP (readP_to_S)\nimport qualified Text.Read as R\nimport Text.Megaparsec\n"
        self.assertEqual(self.scan(source), ["2: imports Text.ParserCombinators.ReadP", "3: imports Text.Read", "4: imports Text.Megaparsec"])

    def test_finds_read_and_its_relatives_qualified_or_not(self) -> None:
        source = "f = read s\ng = Prelude.reads s\nh = R.readMaybe t\ndata T = T deriving (Show, Read)\n"
        self.assertEqual(self.scan(source), ["1: uses read", "2: uses Prelude.reads", "3: uses R.readMaybe", "4: derives Read"])

    def test_ignores_comments_strings_and_longer_names(self) -> None:
        source = '-- read the input\n{- reads {- nested -} read -}\nreadDatum = "read" <> readAll\nx = \'r\' -- lex\ny = a --> b\n'
        self.assertEqual(self.scan(source), [])


class BuildTools(unittest.TestCase):
    def test_counts_the_build_tools_of_the_library_and_the_binaries_only(self) -> None:
        cabal = "library\n  build-depends: base\n  build-tool-depends: happy:happy\nexecutable glados\n  main-is: Main.hs\ntest-suite unit\n  build-tool-depends: hspec-discover:hspec-discover\n"
        self.assertEqual(check_rules.build_tools(cabal), ["happy:happy"])


if __name__ == "__main__":
    unittest.main()
