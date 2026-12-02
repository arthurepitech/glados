"""ci/coverage.py: the counts of hpc's files, and the record of the figures the page shows."""

import contextlib
import importlib.util
import io
import json
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

SPEC = importlib.util.spec_from_file_location("coverage_script", Path(__file__).resolve().parents[2] / "ci" / "coverage.py")
assert SPEC is not None and SPEC.loader is not None
coverage = importlib.util.module_from_spec(SPEC)
sys.modules["coverage_script"] = coverage
SPEC.loader.exec_module(coverage)

# Three expressions on three lines, the first two run; one if, its true outcome taken.
TIX = 'Tix [TixModule "glados-1.0.0-inplace/Glados.Example" 1 5 [1,4,0,2,0]]'
MIX = 'Mix "src/Glados/Example.hs" 0 0 8 [(1:1-1:5,ExpBox False),(2:1-2:5,ExpBox False),(3:1-3:5,ExpBox False),(2:3-2:9,BinBox CondBinBox True),(2:3-2:9,BinBox CondBinBox False)]'


class Examples(unittest.TestCase):
    def test_reads_the_last_summary_hspec_prints(self) -> None:
        log = "Finished in 0.1 seconds\n3 examples, 0 failures\nrerun\nFinished in 2.5 seconds\n166 examples, 0 failures\n"
        self.assertEqual(coverage.examples(log), 166)

    def test_counts_a_run_with_pending_examples(self) -> None:
        self.assertEqual(coverage.examples("1 example, 0 failures, 1 pending\n"), 1)

    def test_refuses_a_run_with_failures_or_without_a_summary(self) -> None:
        with self.assertRaises(ValueError):
            coverage.examples("166 examples, 2 failures\n")
        with self.assertRaises(ValueError):
            coverage.examples("Build failed\n")


class Counts(unittest.TestCase):
    def test_adds_up_and_gives_a_percent(self) -> None:
        total = coverage.Count(2, 3) + coverage.Count(1, 1)
        self.assertEqual((total.covered, total.total), (3, 4))
        self.assertEqual(total.percent(), 75.0)
        self.assertEqual(coverage.Count().percent(), 100.0)


class Main(unittest.TestCase):
    def run_main(self, directory: Path, minimum: str) -> tuple[int, dict[str, object]]:
        (directory / "mix").mkdir()
        (directory / "mix" / "Glados.Example.mix").write_text(MIX, encoding="utf-8")
        (directory / "all.tix").write_text(TIX, encoding="utf-8")
        (directory / "unit.log").write_text("166 examples, 0 failures\n", encoding="utf-8")
        (directory / "integration.log").write_text("156 examples, 0 failures\n", encoding="utf-8")
        output = directory / "tests.json"
        arguments = [str(directory / "all.tix"), str(directory / "mix"), minimum, "--record", str(output)]
        arguments += ["--suite", f"unit={directory / 'unit.log'}", "--suite", f"integration={directory / 'integration.log'}"]
        with mock.patch.dict(os.environ, {"GITHUB_SHA": "0123abc"}), contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
            status = coverage.main(arguments)
        return status, json.loads(output.read_text(encoding="utf-8"))

    def test_records_the_suites_and_the_coverage_of_the_commit(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            status, recorded = self.run_main(Path(directory), "50")
        self.assertEqual(status, 0)
        self.assertEqual(
            recorded,
            {
                "commit": "0123abc",
                "suites": {"unit": 166, "integration": 156},
                "lines": {"covered": 2, "total": 3},
                "branches": {"covered": 1, "total": 2},
                "minimum": 50.0,
            },
        )

    def test_fails_under_the_minimum_and_still_records(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            status, recorded = self.run_main(Path(directory), "80")
        self.assertEqual(status, 1)
        self.assertEqual(recorded["lines"], {"covered": 2, "total": 3})


if __name__ == "__main__":
    unittest.main()
