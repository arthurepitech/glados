# 2. Part 1 against Chez Scheme

Status: accepted

## Context

The subject asks part 1 to behave like Chez Scheme where it says nothing else, but also to
stop at the first error with status 84 and to show errors as `*** ERROR : variable foo is not
bound.`, while Chez's REPL prints `Exception: variable foo is not bound` and reads on.

## Decision

- Chez Scheme 10.0.0 (Debian 13, pinned by digest and by a snapshot of the archive) runs
  each program of `tests/golden/lisp` through `tests/golden/driver.ss`: Chez's reader,
  evaluator and `write`, and at the first error Chez's own message, as `display-condition`
  words it, in the subject's format, then exit 84. `ci/record_chez.sh` records the outputs in
  `tests/golden/chez/`; CI records them again and fails when they change.
- GLaDOS mirrors what Chez's expander and compiler decide, not only what its REPL prints:
  a whole top-level form is checked before it runs; an arity error quotes the call when the
  procedure is known statically (a builtin by its name, a lambda, a local bound to one) and
  names the procedure otherwise; a closure without free local variables and a literal are one
  object each, for `eq?`; a procedure takes the name of the variable it is bound to.
- What GLaDOS does not do is refused by name (`1.5`, quasiquote, `set!`), never misread.
  `tests/golden/differences.txt` lists the programs where GLaDOS differs on purpose, with the
  reason, and its own outputs are kept in `tests/golden/glados/`.

## Consequences

The integration tests compare every program, and check that each listed difference is still
one. The page shows Chez's recording next to GLaDOS's run, with the reason when they differ.
