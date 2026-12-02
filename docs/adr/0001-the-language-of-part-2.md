# 1. The language of part 2

Status: accepted

## Context

The subject leaves the language to the team, with rules: a grammar in BNF, not line
oriented, syntactic sugar, infix operators with the expected priorities, operators the
program defines with their own priority, and compilation to a list of instructions. The
team's language looks like Python.

## Decision

- Python's look: indentation makes blocks, through `INDENT` and `DEDENT` tokens from the
  layout pass of the lexer, as in Python's own grammar. A line goes on inside brackets,
  after an operator, a comma, `=` or a keyword that cannot end a statement, and after a
  backslash, so any expression can be split over lines.
- Operators work as in Haskell: precedence 0 to 9 and associativity, declared with `infixl`,
  `infixr` and `infix` anywhere in the program (a first pass over the tokens collects the
  declarations before parsing), `infixl 9` by default, no mixing of one precedence grouped
  two ways. The built-in operators keep Python's priorities on that scale, and comparisons
  do not chain. A defined operator is a function named by its symbols: `a <+> b` is the
  call `(<+>)(a, b)`.
- Conditions need a bool: a condition of another type is an error, not a truthiness.
- Lists and strings are values: assigning an element gives the variable a new list.
- Scopes follow Python's rule (a name assigned in a function is local to all of it), but a
  nested function captures the variables around it by value when its `def` runs, and sees
  itself. Captures need no cells, and the reference interpreter and the virtual machine
  agree on them simply; the price is that a nested function does not see later changes of
  the variables it captured.
- Errors name the file, the line and the column, as compilers do, and exit with 84.

## Consequences

The reference interpreter, simple on purpose, walks the tree with environments of names;
the compiler resolves names once to slots, captures or globals. Generated programs run
through both must print the same. Strict conditions and value semantics make that
comparison exact.
