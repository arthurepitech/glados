"""Lines and branches of src/ covered, from an hpc .tix file and the .mix files of the library.

A line counts when an expression starts on it; it is covered when one of them ran. A branch is
each outcome of a guard, an if or a qualifier (true and false), and each alternative of a case.
Guards that are always true (otherwise, True) have no false outcome to cover and are left out.

With --record, it also writes what the page shows of the tests, for the commit they ran on
(GITHUB_SHA): how many examples each suite ran, from the summary hspec prints, and the
coverage. The page shows these figures only when they are of the commit it is built from.

Usage: python3 ci/coverage.py ALL.tix MIX_DIRECTORY MINIMUM_PERCENT
           [--record tests.json --suite unit=UNIT.log --suite integration=INTEGRATION.log]
"""

from __future__ import annotations

import argparse
import json
import os
import re
import sys
from dataclasses import dataclass, field
from pathlib import Path

TIX_MODULE = re.compile(r'TixModule "([^"]+)" \d+ \d+ \[([0-9,]*)\]')
MIX_HEADER = re.compile(r'^Mix "([^"]+)"')
# "166 examples, 0 failures", the last line hspec prints.
SUMMARY = re.compile(r"^(\d+) examples?, (\d+) failures?", re.MULTILINE)
MIX_BOX = re.compile(r"\((\d+):(\d+)-(\d+):(\d+),(ExpBox (True|False)|TopLevelBox \[[^\]]*\]|LocalBox \[[^\]]*\]|BinBox (\w+) (True|False))\)")


@dataclass
class Module:
    source: str
    lines: dict[int, bool] = field(default_factory=dict)
    branches: list[bool] = field(default_factory=list)


def measure(source: str, mix: str, counts: list[int]) -> Module:
    module = Module(source)
    text = Path(source).read_text(encoding="utf-8").split("\n") if Path(source).exists() else []
    boxes = MIX_BOX.findall(mix)
    if len(boxes) != len(counts):
        raise SystemExit(f"{source}: {len(boxes)} boxes in the .mix file, {len(counts)} counts in the .tix file")
    for (line, col, end_line, end_col, label, alternative, condition, _outcome), count in zip(boxes, counts):
        start = int(line)
        if label.startswith("ExpBox"):
            module.lines[start] = module.lines.get(start, False) or count > 0
            if alternative == "True":
                module.branches.append(count > 0)
        elif condition:
            span = text[start - 1][int(col) - 1 : int(end_col)] if start == int(end_line) and start <= len(text) else ""
            if span.strip() not in ("otherwise", "True"):
                module.branches.append(count > 0)
    return module


@dataclass(frozen=True)
class Count:
    covered: int = 0
    total: int = 0

    def __add__(self, other: Count) -> Count:
        return Count(self.covered + other.covered, self.total + other.total)

    def percent(self) -> float:
        return 100.0 * self.covered / self.total if self.total else 100.0

    def __str__(self) -> str:
        return f"{self.percent():6.1f}% {self.covered:>4}/{self.total:<4}"


def modules_of(tix_path: str, mix_directory: str) -> list[Module]:
    modules = []
    for name, numbers in TIX_MODULE.findall(Path(tix_path).read_text(encoding="utf-8")):
        module_name = name.split("/")[-1]
        mix_path = Path(mix_directory) / f"{module_name}.mix"
        if not module_name.startswith("Glados.") or not mix_path.exists():
            continue
        mix = mix_path.read_text(encoding="utf-8")
        header = MIX_HEADER.search(mix)
        source = header.group(1) if header else module_name
        modules.append(measure(source, mix, [int(n) for n in numbers.split(",") if n]))
    if not modules:
        raise SystemExit("no module of the library in the .tix file")
    return modules


def report(modules: list[Module]) -> tuple[Count, Count]:
    """Prints lines and branches per module and in total, and returns the totals."""
    lines, branches = Count(), Count()
    print(f"{'module':<40} {'lines':>16} {'branches':>16}")
    for m in sorted(modules, key=lambda m: m.source):
        module_lines, module_branches = Count(sum(m.lines.values()), len(m.lines)), Count(sum(m.branches), len(m.branches))
        lines, branches = lines + module_lines, branches + module_branches
        print(f"{m.source:<40} {module_lines} {module_branches}")
    print(f"{'total':<40} {lines} {branches}")
    return lines, branches


def examples(log: str) -> int:
    """How many examples hspec ran, from the summary it prints last; a run with failures has no count."""
    found = SUMMARY.findall(log)
    if not found:
        raise ValueError("no hspec summary in the log")
    ran, failed = found[-1]
    if int(failed):
        raise ValueError(f"{failed} failures in the log")
    return int(ran)


def record(commit: str, suites: dict[str, int], lines: Count, branches: Count, minimum: float) -> dict[str, object]:
    """What the page shows of the tests, for the commit they ran on."""
    return {
        "commit": commit,
        "suites": suites,
        "lines": {"covered": lines.covered, "total": lines.total},
        "branches": {"covered": branches.covered, "total": branches.total},
        "minimum": minimum,
    }


def main(arguments: list[str]) -> int:
    parser = argparse.ArgumentParser(description="Lines and branches of src/ covered, from hpc's files.")
    parser.add_argument("tix")
    parser.add_argument("mix_directory")
    parser.add_argument("minimum", type=float)
    parser.add_argument("--record", help="writes the counts of the suites and the coverage to this JSON file")
    parser.add_argument("--suite", action="append", default=[], metavar="NAME=LOG", help="a suite and the log of its run, for --record")
    options = parser.parse_args(arguments)
    lines, branches = report(modules_of(options.tix, options.mix_directory))
    if options.record is not None:
        suites = {name: examples(Path(log).read_text(encoding="utf-8")) for name, _, log in (s.partition("=") for s in options.suite)}
        commit = os.environ.get("GITHUB_SHA", "unknown")
        Path(options.record).write_text(json.dumps(record(commit, suites, lines, branches, options.minimum), indent=2) + "\n", encoding="utf-8")
    if lines.percent() < options.minimum or branches.percent() < options.minimum:
        print(f"coverage below {options.minimum:.0f} %", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
