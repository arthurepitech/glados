# GLaDOS

Generic Language and Data Operand Syntax, the Epitech third-year functional programming
project (B-FUN-500), in Haskell. Part 1 is a LISP that behaves like Chez Scheme. Part 2 is a
language of its own, with Python's look and infix operators a program defines with their
priority, compiled to bytecode and run by a stack-based virtual machine. The same Haskell,
compiled to WebAssembly, runs the page where both can be tried:
[glados.adsdevelopment.site](https://glados.adsdevelopment.site).

```bash
make
echo '(define (fact x) (if (eq? x 1) 1 (* x (fact (- x 1))))) (fact 10)' | ./glados --lisp
./glados examples/glados/operators.gld
./glados --compile operators.gbc examples/glados/operators.gld && ./glados-vm operators.gbc
```

Every error writes its message on the error output and exits with status 84.

## The subject's rules, and how they are checked

The subject is public in
[Studio-17/Epitech-Subjects](https://github.com/Studio-17/Epitech-Subjects/blob/main/Semester-5/B-FUN-500/GlaDOS/GlaDOS/B-FUN-500_GLaDOS.pdf).

| Rule | Where | Checked by |
| --- | --- | --- |
| Binary `glados`, Haskell, a Makefile with `re`, `clean` and `fclean`, any build tool | `Makefile`, `glados.cabal`, `stack.yaml` | `ci/check_rules.py` runs each rule and checks what it leaves |
| No parsing library, neither an external one nor base's (`ReadP`, `Text.Read`) | every parser is in `src/` | `ci/check_rules.py`: the dependency closure of the library and the binaries resolved by Stack on the pinned snapshot, a scan of every source for parsing imports and for `read` and its relatives, and the build tools; `.hlint.yaml` refuses the same modules and functions |
| Errors on the error output, exit status 84 | `src/Glados/Cli.hs`, `src/Glados/Common/Output.hs` | `ci/check_rules.py` makes every kind of error happen; the integration tests check each message |
| Part 0: unit and integration tests, coverage, CI and CD with a release build | `tests/`, `.github/workflows/` | CI: hspec and QuickCheck, the binaries run on every example, hpc coverage of at least 80 % of lines and branches; the release build of each commit is kept, and a version tag publishes a release |
| Part 1: a LISP that behaves like Chez Scheme, read from the standard input, stopping at the first error | `src/Glados/Lisp/` | 87 programs run by Chez Scheme 10 in a pinned image, their outputs recorded in `tests/golden/chez/` and compared with GLaDOS's |
| Part 1 kept in the final build | `glados --lisp`, or a file ending in `.scm` | integration tests |
| Part 2: a grammar in BNF, not line oriented, syntactic sugar, infix operators with priorities, operators defined by the program | `docs/language.md`, `src/Glados/Lang/` | unit and property tests of the lexer and the parser |
| Part 2: compilation to bytecode written to a file, run by another program | `src/Glados/Bytecode/`, `src/Glados/Vm/`, `glados-vm` | 500 generated programs per run, compiled and interpreted: the same output; the bytecode file read back and damaged |

`rules.json`, the record CI writes, holds the dependency closure: 19 packages, all of them
shipped with GHC (base, containers, bytestring, array, transformers, filepath and what
they depend on), none of them a parsing library. `parsec` ships with GHC as well; it is not
in the closure. The page shows the record, and calls it verified only for the commit it is
built from.

## Part 1: the LISP

`./glados --lisp < program.scm` reads each form, expands it, evaluates it and writes its
value as Chez Scheme's REPL shows it, until the end or the first error. It has integers of
any size, booleans, symbols, strings, pairs and procedures; `quote`, `if`, `define`,
`lambda`, `let` (named too), `cond`, `and`, `or` and `begin`, internal definitions with
letrec* semantics; the builtins `+ - * div mod < > <= >= = eq? not car cdr cons list null?
pair? list? length display write newline`.

What makes it behave like Chez: its errors (`*** ERROR in car : 1 is not a pair.` for
Chez's `Exception in car: 1 is not a pair`, in the subject's format), R6RS `div` and `mod`,
`eq?` comparing pairs, strings and procedures as objects (a literal is one object, a closure
without free variables is allocated once), the call quoted in arity errors when the
procedure is known, procedures named after the variable bound to them, symbols escaped as
Chez writes them, and proper tail calls: the evaluator is a CEK machine whose continuation
lives on the heap.

Chez runs the comparison programs through `tests/golden/driver.ss`, which follows the
subject's rules: it stops at the first error, words Chez's own message in the subject's
format and exits with 84. Where GLaDOS differs on purpose, `tests/golden/differences.txt`
says why: numbers are integers only, `set!` and quasiquote are not part of it, operands are
evaluated from left to right, `eq?` compares every integer by value.

## Part 2: the GLaDOS language

```python
infixl 1 |>

def (|>)(value, function):
    return function(value)

def fact(n):
    return 1 if n <= 1 else n * fact(n - 1)

print(10 |> fact)
```

Blocks by indentation, `def`, `lambda`, `if`/`elif`/`else`, `while`, `for`, `break`,
`continue`; integers of any size, floats, bools, strings, lists, `None` and functions;
`print`, `input`, `len`, `str`, `int`, `float`, `range`, `abs`, `min`, `max`. Operators have
Python's priorities; a program defines its own with `def (op)(a, b)` and gives them a fixity
with `infixl`, `infixr` or `infix`, as in Haskell. Conditions must be bools. A returned call
replaces its caller, so tail recursion runs in constant space.
[docs/language.md](docs/language.md) is the reference: the grammar in EBNF, the priorities,
the semantics, the builtins and the instructions of the virtual machine.

`glados` compiles to bytecode and runs it on the virtual machine; `--compile FILE` writes the
bytecode instead, for `glados-vm`; `--tokens`, `--ast`, `--bytecode` and `--explain` show
each stage; `--interpret` runs the reference interpreter that the tests compare the
compiler and the machine with.

## Build

Requirements: [Stack](https://docs.haskellstack.org/), which installs GHC 9.10.3 for the
snapshot of `stack.yaml`, and make.

```bash
make            # glados and glados-vm
make re         # from scratch
make clean      # the build files, not the binaries
make fclean     # everything
make docs       # the API reference, generated by Haddock, in build/api
```

`sh ci/docker.sh 'make'` builds in the CI image instead (`ci/env/Dockerfile`: GHC, Stack,
hlint and ormolu, pinned).

## Tests

| Command | What runs |
| --- | --- |
| `make unit` | hspec and QuickCheck, module by module: the reader and the pretty printer read back what they print, evaluator laws, Python's semantics of the operations, Chez's errors, bytecode files read back and damaged, and 500 generated programs run by both the virtual machine and the reference interpreter |
| `make integration` | the binaries the Makefile built: every example from a file, from the standard input, interpreted and through `glados-vm`; part 1 against Chez Scheme's recorded outputs; the command lines |
| `make coverage` | lines and branches of `src/` run by both suites, with hpc (the binaries are built with coverage too); fails under 80 %, and writes the figures the page shows to `tests.json` |
| `make lint` | hlint with the restrictions of `.hlint.yaml`, and ormolu |
| `make check` | the subject's rules, written to `rules.json` |
| `make chez` | Chez Scheme's outputs, recorded again in its pinned image (Docker) |
| `make -C web test` | the page: Vitest (the WebAssembly build against the native outputs) and Playwright on a desktop, a Pixel 7 and an iPhone 15 |

CI runs them all on each push, in pinned images, checks the workflows with actionlint and
zizmor and the history with gitleaks, and on `main` publishes the site as a signed image
(`ghcr.io/arthurepitech/glados-web`), scanned by Trivy, with provenance and SBOM
attestations. The image holds the [API reference](https://glados.adsdevelopment.site/api/index.html),
generated by Haddock (`make docs`) and served by the site under `api/`. No workflow needs a
secret: the jobs use only the token GitHub gives each run.

## The web page

`web/` compiles the same sources and cabal file to WebAssembly with GHC's wasm backend
(GHC 9.10, from ghc-wasm-meta pinned by commit, each download checked against its hash):
`glados.wasm` is the real `glados`, run in a worker by browser_wasi_shim, with the page's
program as a file or as the standard input. Part 1's playground shows Chez's recorded
output beside GLaDOS's; part 2's shows the tokens, the tree, the bytecode and its file, and
the virtual machine one instruction at a time. See [web/README.md](web/README.md) and
[THIRD-PARTY.md](THIRD-PARTY.md).

## Layout

| Folder | Content |
| --- | --- |
| `src/Glados/Lisp/` | Part 1: reader, expander, evaluator, builtins, printer |
| `src/Glados/Lang/` | Part 2: lexer, parser, fixities, syntax tree, pretty printer, values, reference interpreter |
| `src/Glados/Bytecode/`, `src/Glados/Vm/` | The compiler, the bytecode file, the listing, the virtual machine |
| `src/Glados/Cli.hs`, `app/` | The command lines of `glados` and `glados-vm` |
| `tests/` | Unit and integration tests, part 1's comparison suite and Chez's recordings, the tests of the CI scripts |
| `examples/` | Programs of both parts |
| `docs/` | The language reference and the decisions (`docs/adr/`) |
| `ci/` | The CI images, the rules check, coverage, Chez's recording, the API reference |
| `web/` | The page: the WebAssembly build, TypeScript, tests |

## About

Epitech project (third year, 2024 and 2025), built by a team of four.
