"""The subject's rules, checked on what the Makefile builds, recorded in a JSON file.

- No parsing library: the full dependency closure of the library and the binaries, as Stack
  resolves it on the pinned snapshot (test suites excluded), holds none; no source of src/ or
  app/ imports a parsing module (base's ReadP and Text.Read included) or calls read and its
  relatives; the library and the binaries need no parser generator as a build tool.
- The Makefile: all builds glados and glados-vm, a second make rebuilds nothing, clean keeps
  the binaries, fclean removes them, re builds them again.
- Errors: a message on the error output and exit status 84, in every kind of error.

The site shows the record; it trusts it only for the commit it is built from.

Usage: python3 ci/check_rules.py OUTPUT.json  (run at the root, in the CI image)
"""

from __future__ import annotations

import json
import os
import platform
import re
import subprocess
import sys
import tempfile
import time
from dataclasses import dataclass
from pathlib import Path

# Packages that parse text for you: by name, and by what their names contain.
PARSING_PACKAGES = {
    "alex",
    "attoparsec",
    "earley",
    "frisby",
    "happy",
    "megaparsec",
    "parsec",
    "parser-combinators",
    "parsers",
    "peggy",
    "polyparse",
    "readp",
    "trifecta",
    "uu-parsinglib",
}
PARSING_FRAGMENTS = ("parsec", "parser", "regex", "earley", "attoparsec", "peg-")

# Modules that parse, base's own included, and the functions of base that parse with them.
PARSING_MODULES = (
    "Text.ParserCombinators",
    "Text.Read",
    "Text.Parsec",
    "Text.Megaparsec",
    "Data.Attoparsec",
    "Text.Regex",
    "Text.Trifecta",
    "Text.Earley",
    "Text.Parser",
    "Data.ByteString.Lex",
)
PARSING_FUNCTIONS = {
    "read",
    "reads",
    "readMaybe",
    "readEither",
    "readsPrec",
    "readPrec",
    "readList",
    "readListPrec",
    "readParen",
    "lex",
    "readLn",
    "readIO",
    "readDec",
    "readHex",
    "readOct",
    "readBin",
    "readInt",
    "readSigned",
    "readFloat",
    "lexDigits",
    "readLitChar",
    "lexLitChar",
    "readP_to_S",
    "readS_to_P",
}

IDENTIFIER = re.compile(r"[A-Za-z_][A-Za-z0-9_']*(?:\.[A-Za-z_][A-Za-z0-9_']*)*")
IMPORT = re.compile(r"^import\s+(?:qualified\s+)?([A-Z][A-Za-z0-9_.]*)", re.MULTILINE)
DERIVING_READ = re.compile(r"\bderiving\b[^\n]*\bRead\b")


def is_parsing_package(name: str) -> bool:
    lowered = name.lower()
    return lowered in PARSING_PACKAGES or any(fragment in lowered for fragment in PARSING_FRAGMENTS)


def strip_comments_and_strings(source: str) -> str:
    """Haskell code with comments, string and character literals blanked out, lines kept."""
    out: list[str] = []
    i, depth = 0, 0
    while i < len(source):
        two = source[i : i + 2]
        c = source[i]
        if depth > 0:
            if two == "{-":
                depth, i = depth + 1, i + 2
            elif two == "-}":
                depth, i = depth - 1, i + 2
            else:
                out.append("\n" if c == "\n" else " ")
                i += 1
        elif two == "{-":
            depth, i = 1, i + 2
        elif two == "--" and (i + 2 >= len(source) or not source[i + 2] in "!#$%&*+./<=>?@\\^|~:"):
            while i < len(source) and source[i] != "\n":
                i += 1
        elif c == '"':
            i += 1
            while i < len(source) and source[i] != '"':
                i += 2 if source[i] == "\\" else 1
            i += 1
            out.append('""')
        elif c == "'" and i + 2 < len(source) and (source[i + 2] == "'" or source[i + 1] == "\\"):
            end = source.index("'", i + 2) if source[i + 1] == "\\" else i + 2
            out.append("' '")
            i = end + 1
        else:
            out.append(c)
            i += 1
    return "".join(out)


@dataclass
class Finding:
    file: str
    line: int
    what: str


def scan_source(path: str, source: str) -> list[Finding]:
    """Imports of parsing modules, calls of base's parsing functions, derived Read instances."""
    code = strip_comments_and_strings(source)
    findings: list[Finding] = []
    for match in IMPORT.finditer(code):
        module = match.group(1)
        if any(module == m or module.startswith(m + ".") for m in PARSING_MODULES):
            findings.append(Finding(path, code.count("\n", 0, match.start()) + 1, f"imports {module}"))
    for number, line in enumerate(code.split("\n"), start=1):
        if line.startswith("import "):
            continue
        for word in IDENTIFIER.findall(line):
            name = word.split(".")[-1]
            if name in PARSING_FUNCTIONS:
                findings.append(Finding(path, number, f"uses {word}"))
        if DERIVING_READ.search(line):
            findings.append(Finding(path, number, "derives Read"))
    return findings


def build_tools(cabal: str) -> list[str]:
    """Build tools of the library and the executables (test suites excluded)."""
    tools: list[str] = []
    section = ""
    for line in cabal.split("\n"):
        if line and not line[0].isspace():
            section = line.split()[0].lower()
        elif section in ("library", "executable") and "build-tool" in line:
            tools.append(line.split(":", 1)[1].strip())
    return tools


def run(command: list[str], input_text: str = "", timeout: int = 1800) -> subprocess.CompletedProcess[str]:
    return subprocess.run(command, input=input_text, capture_output=True, text=True, timeout=timeout, check=False)


def dependencies() -> list[dict[str, object]]:
    """The closure of the library and the binaries, with versions, licences and origin."""
    versions = run(["stack", "ls", "dependencies", "--separator", " "]).stdout.split("\n")
    licences = dict(line.split(" ", 1) for line in run(["stack", "ls", "dependencies", "--license", "--separator", " "]).stdout.split("\n") if " " in line)
    boot = set(run(["ghc-pkg", "list", "--global", "--simple-output", "--names-only"]).stdout.split())
    packages = []
    for line in versions:
        if " " not in line:
            continue
        name, version = line.split(" ", 1)
        packages.append(
            {
                "name": name,
                "version": version,
                "license": licences.get(name, ""),
                "ships_with_ghc": name in boot,
                "parsing": is_parsing_package(name),
            }
        )
    if not packages:
        raise SystemExit("stack ls dependencies listed nothing")
    return packages


def binaries_exist() -> bool:
    return all(os.access(name, os.X_OK) for name in ("glados", "glados-vm"))


def makefile_rules() -> dict[str, bool]:
    """Runs each rule and checks what it leaves."""
    rules: dict[str, bool] = {}
    rules["fclean"] = run(["make", "fclean"]).returncode == 0 and not os.path.exists("glados") and not os.path.exists("glados-vm")
    rules["all"] = run(["make"]).returncode == 0 and binaries_exist()
    built = os.path.getmtime("glados") if rules["all"] else 0.0
    time.sleep(1)
    rules["nothing to rebuild"] = run(["make"]).returncode == 0 and rules["all"] and os.path.getmtime("glados") == built
    rules["clean"] = run(["make", "clean"]).returncode == 0 and binaries_exist() and not os.path.isdir(".stack-work/dist")
    rules["re"] = run(["make", "re"]).returncode == 0 and binaries_exist()
    return rules


@dataclass
class ErrorCase:
    name: str
    command: list[str]
    input_text: str = ""


def error_cases(directory: str) -> list[ErrorCase]:
    not_bytecode = os.path.join(directory, "not-bytecode.gbc")
    Path(not_bytecode).write_text("print(1)\n")
    return [
        ErrorCase("part 1: an unbound variable", ["./glados", "--lisp"], "(* foo 2)\n"),
        ErrorCase("part 1: a reader error", ["./glados", "--lisp"], "(+ 1\n"),
        ErrorCase("part 2: a syntax error", ["./glados"], "x = (1 +\n"),
        ErrorCase("part 2: an error found by the compiler", ["./glados"], "return 1\n"),
        ErrorCase("part 2: an error at run time", ["./glados"], "print(1 / 0)\n"),
        ErrorCase("an unknown option", ["./glados", "--bogus"]),
        ErrorCase("a file that does not exist", ["./glados", "no-such-file.gld"]),
        ErrorCase("glados-vm: a file that is not bytecode", ["./glados-vm", not_bytecode]),
    ]


def exit_statuses() -> list[dict[str, object]]:
    """Every error exits with 84 and writes its message on the error output only."""
    results: list[dict[str, object]] = []
    with tempfile.TemporaryDirectory() as directory:
        for case in error_cases(directory):
            done = run(case.command, case.input_text, timeout=60)
            ok = done.returncode == 84 and done.stderr.strip() != "" and done.stdout == ""
            results.append({"case": case.name, "status": done.returncode, "message": done.stderr.strip().split("\n")[0], "ok": ok})
        success = run(["./glados"], "print(42)\n", timeout=60)
        results.append({"case": "a program without error", "status": success.returncode, "message": "", "ok": success.returncode == 0 and success.stdout == "42\n"})
    return results


def first_line(command: list[str]) -> str:
    return run(command).stdout.strip().split("\n")[0]


def main(output: str) -> int:
    packages = dependencies()
    sources = sorted(str(p) for root in ("src", "app") for p in Path(root).rglob("*.hs"))
    findings = [f for path in sources for f in scan_source(path, Path(path).read_text(encoding="utf-8"))]
    tools = build_tools(Path("glados.cabal").read_text(encoding="utf-8"))
    makefile = makefile_rules()
    statuses = exit_statuses()
    snapshot = re.search(r"^snapshot:\s*(\S+)", Path("stack.yaml").read_text(encoding="utf-8"), re.MULTILINE)
    passed = (
        not any(p["parsing"] for p in packages)
        and not findings
        and not tools
        and all(makefile.values())
        and all(s["ok"] for s in statuses)
    )
    record = {
        "commit": os.environ.get("GITHUB_SHA", "unknown"),
        "runner": f"{platform.system()} {platform.machine()}",
        "image": os.environ.get("CHECK_IMAGE", ""),
        "compiler": first_line(["ghc", "--version"]),
        "snapshot": snapshot.group(1) if snapshot else "",
        "stack": first_line(["stack", "--numeric-version"]),
        "packages": packages,
        "sources": {"files": len(sources), "findings": [f.__dict__ for f in findings]},
        "build_tools": tools,
        "makefile": makefile,
        "errors": statuses,
        "passed": passed,
    }
    Path(output).write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")
    for line in (
        f"{len(packages)} packages in the closure, {sum(1 for p in packages if p['parsing'])} parsing libraries",
        f"{len(sources)} sources scanned, {len(findings)} findings",
        f"Makefile rules: {makefile}",
        f"errors exiting with 84: {sum(1 for s in statuses if s['ok'])}/{len(statuses)}",
    ):
        print(line)
    for f in findings:
        print(f"{f.file}:{f.line}: {f.what}", file=sys.stderr)
    return 0 if passed else 1


if __name__ == "__main__":
    if len(sys.argv) != 2:
        raise SystemExit("usage: python3 ci/check_rules.py OUTPUT.json")
    sys.exit(main(sys.argv[1]))
