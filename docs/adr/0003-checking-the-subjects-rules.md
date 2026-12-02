# 3. Checking the subject's rules

Status: accepted

## Context

The subject forbids any parsing library, "neither as an external module, nor included in the
base distribution": parsec, which ships with GHC, and base's `ReadP` (behind `read`) as much
as megaparsec. It asks for a Makefile with `re`, `clean` and `fclean`, and status 84 on errors.

## Decision

- The library and the binaries depend only on packages that ship with GHC. `ci/check_rules.py`
  asks Stack for the full closure of their dependencies on the pinned snapshot (test suites
  excluded) and fails on any package that parses, by name or family; it also fails on a
  parser generator among the build tools.
- It scans every source of `src/` and `app/`, comments and strings removed, for imports of
  parsing modules (`Text.Read` and `Text.ParserCombinators` included), for `read` and the
  functions of base that parse, and for derived `Read` instances. `.hlint.yaml` refuses the
  same modules and functions, and the partial functions of the Prelude.
- Numbers, escapes and UTF-8 are read by hand, digit by digit; floats are read exactly and
  rounded once with `fromRational`.
- It runs each Makefile rule and checks what it leaves, then makes every kind of error happen
  and checks the status and the error output. Everything goes to `rules.json`, which the page
  shows, verified only for the commit it is built from.

## Consequences

The tests may use anything (hspec's closure has a lexer); only what is delivered is checked.
