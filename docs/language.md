# The GLaDOS language

The language of part 2 looks like Python: blocks by indentation, `def`, `if`, `while`,
`for`, `lambda`. It adds infix operators that a program defines, with the priority it gives
them, as in Haskell. `glados` compiles a program to bytecode and runs it on its virtual
machine; `glados --compile` writes the bytecode to a file for `glados-vm`.

```python
infixl 1 |>

def (|>)(value, function):
    return function(value)

def fact(n):
    return 1 if n <= 1 else n * fact(n - 1)

print(10 |> fact)        # 3628800
```

## Lexical structure

- **Comments** start with `#` and run to the end of the line.
- **Names** are letters, digits and `_`, not starting with a digit. These are keywords:
  `and break continue def elif else False for if in infix infixl infixr lambda None not or
  pass return True while`.
- **Integers** are decimal digits, of any size. **Floats** have a fraction, an exponent or
  both: `2.5`, `1e3`, `6.02e23`. They are read exactly, then rounded once to the nearest
  double.
- **Strings** are in single or double quotes, on one line, with the escapes `\n \t \r \0 \\
  \' \"`.
- **Operators** are runs of the characters `+ - * / % < > = ! & | ^ ~ ? @ $ .`. A run is
  always one operator: write `x == -1`, not `x==-1`. `=` alone assigns; `+=`, `-=`, `*=`,
  `/=`, `//=`, `%=` and `**=` assign with an operation.

## Lines and blocks

A statement ends at the end of its line, and a block is a run of lines indented deeper than
the line that opens it, with spaces only. The lexer turns indentation into `INDENT` and
`DEDENT` tokens and the end of a statement into `NEWLINE`, as Python's does.

The language is not line oriented: a line continues on the next one inside parentheses or
brackets, after an operator, a comma, `=`, or a keyword that cannot end a statement (`and`,
`or`, `not`, `if`, `else`, `in`...), and after a backslash. Any expression can therefore be
split over several lines:

```python
total = first_term +
        second_term * factor
```

## Grammar

In EBNF over the tokens: `NAME`, `INT`, `FLOAT`, `STRING`, `OPERATOR`, `NEWLINE`, `INDENT`,
`DEDENT`, `EOF`, and the keywords and punctuation in quotes.

```ebnf
program     = { statement } EOF ;

statement   = simple NEWLINE
            | "def" function-name "(" [ names ] ")" ":" block
            | "if" expression ":" block { "elif" expression ":" block } [ "else" ":" block ]
            | "while" expression ":" block
            | "for" NAME "in" expression ":" block
            | fixity NEWLINE ;

block       = simple NEWLINE
            | NEWLINE INDENT statement { statement } DEDENT ;

simple      = "pass" | "break" | "continue"
            | "return" [ expression ]
            | target "=" expression
            | target AUGMENTED expression
            | expression ;

target      = NAME | NAME "[" expression "]" ;
function-name = NAME | "(" OPERATOR ")" ;
names       = NAME { "," NAME } ;
fixity      = ( "infixl" | "infixr" | "infix" ) INT OPERATOR { "," OPERATOR } ;

expression  = "lambda" [ names ] ":" expression
            | operators [ "if" operators "else" expression ] ;

operators   = prefix { binary prefix } ;          (* grouped by the fixities below *)
binary      = OPERATOR | "and" | "or" ;
prefix      = "-" prefix | "not" prefix | postfix ;
postfix     = atom { "(" [ arguments ] ")" | "[" subscript "]" } ;
arguments   = expression { "," expression } [ "," ] ;
subscript   = expression | [ expression ] ":" [ expression ] ;

atom        = INT | FLOAT | STRING | "True" | "False" | "None" | NAME
            | "(" OPERATOR ")"
            | "(" expression ")"
            | "[" [ arguments ] "]" ;
```

## Operators and their priorities

Infix operators are grouped by precedence, from 0 (loosest) to 9 (tightest), and by
associativity, as in Haskell. The built-in operators have Python's priorities:

| Precedence | Operators | Groups |
| --- | --- | --- |
| 2 | `or` | to the right |
| 3 | `and` | to the right |
| 4 | `not` (prefix) | |
| 4 | `==` `!=` `<` `<=` `>` `>=` | not at all: `a < b < c` is an error |
| 6 | `+` `-` | to the left |
| 7 | `*` `/` `//` `%` | to the left |
| 8 | `-` (prefix) | |
| 8 | `**` | to the right |

So `-2 ** 2` is `-(2 ** 2)`, `not a == b` is `not (a == b)` and `2 ** -1` is `0.5`. A
conditional `a if test else b` binds looser than every operator, a `lambda` looser still.

A program defines an operator with `def (op)(left, right):` and gives it a fixity with
`infixl`, `infixr` or `infix`, anywhere in the program: the declaration applies to the whole
of it. An operator without a declaration is `infixl 9`. Two operators of the same
precedence that group differently cannot be mixed without parentheses. The built-in
operators keep their meaning and priority.

```python
infixr 5 ++
def (++)(xs, ys):
    return xs + ys
print([1] ++ [2] ++ [3])   # [1, 2, 3]
```

An operator in parentheses is a function: `(+)(1, 2)` is `3`, and `(++)` can be passed to
another function.

## Syntactic sugar

These forms give the same syntax tree, which the tests check:

| Written | Same tree as |
| --- | --- |
| `elif test:` | `else:` then an `if test:` inside |
| `x += e`, and the other augmented assignments | `x = x + e` |
| `xs[i] += e` | `xs[i] = xs[i] + e` |
| `a <+> b`, for an operator the program defines | `(<+>)(a, b)` |

## Values

| Type | Values | Written |
| --- | --- | --- |
| `int` | integers of any size | `42`, `-7` |
| `float` | doubles | `2.5`, `1e-3` |
| `bool` | `True`, `False` | |
| `str` | strings of characters | `"cake"` |
| `list` | lists of any values | `[1, "two", 3.5]` |
| `NoneType` | `None` | |
| `function` | functions, lambdas and builtins | |

Lists and strings are values: `ys = xs` copies, and `xs[i] = v` gives `xs` a new list with
one element replaced, leaving `ys` as it was. Strings cannot be changed by element.

Conditions are strict: `if`, `while`, `and`, `or`, `not` and `a if test else b` need a
`bool`, and anything else is an error rather than a truthiness.

## Operations

- `+ - *` on two integers give an integer; with a float, a float. `/` always gives a float.
  `//` and `%` round toward minus infinity, as in Python, so `-7 // 2` is `-4` and `7 % -3`
  is `-2`. Dividing by zero is an error.
- `**` on integers gives an integer when the exponent is not negative, a float otherwise.
- `+` joins two strings or two lists; `*` repeats a string or a list.
- `==` and `!=` compare any values: numbers by value (an int and a float exactly), strings,
  bools, `None` and lists by content; values of different types are different. Functions
  cannot be compared.
- `< <= > >=` order numbers, strings and lists (lexicographically).
- `xs[i]` and `s[i]` index from 0, and from the end when `i` is negative. `xs[a:b]` slices,
  either bound optional, as in Python.

## Statements

- `name = e` assigns. `name[i] = e` replaces an element of the list in `name`.
- `if`, `elif`, `else`, `while` and `for name in e` (over the elements of a list or the
  characters of a string), with `break` and `continue`.
- `def f(a, b):` defines a function, `return e` returns a value (`None` without one or at
  the end of the body). `pass` does nothing.
- An expression on its own line is evaluated for what it does, such as `print(...)`.

## Functions and scopes

A name assigned anywhere in a function (a parameter, an assignment, a loop variable, a
nested `def`) is local to all of that function, as in Python: reading it before it has a
value is an error. Other names are globals, looked up when the code runs, so functions can
be defined in any order and call each other.

A nested function or a lambda captures the variables of the functions around it as they
are when its `def` or `lambda` runs, and sees itself under its own name, so it can recurse.
A call whose result is returned (`return f(x)`, or the body of a lambda) replaces the
caller: a million such calls run in constant space. Other calls nest up to 100,000 deep.

## Builtins

| Builtin | |
| --- | --- |
| `print(a, b, ...)` | writes its arguments separated by spaces, then a newline |
| `input()`, `input(prompt)` | reads a line of the standard input, after writing the prompt |
| `len(x)` | the length of a string or a list |
| `str(x)`, `int(x)`, `float(x)` | conversions; `int` and `float` read strings, by hand |
| `range(stop)`, `range(start, stop)`, `range(start, stop, step)` | a list of integers |
| `abs(x)`, `min(...)`, `max(...)` | of numbers, or of the elements of one list |

## Errors

An error stops the program: its message goes to the error output, with the file, the line
and the column, and the exit status is 84.

```text
prog.gld:3:20: runtime error: division by zero
prog.gld:1:5: syntax error: this ( is never closed
prog.gld:2:5: error: break outside a loop
```

## Bytecode and virtual machine

The compiler turns each function into instructions for a stack machine: the top level is
function 0. Each instruction is listed by `glados --bytecode`; `glados --compile out.gbc`
writes them to a binary file (the magic `GLADOS`, a version byte, then the constants, the
global names and the functions, read back by a hand-written decoder and verified before
running), and `glados-vm out.gbc` runs it.

| Instruction | Does |
| --- | --- |
| `PUSH_CONST k`, `PUSH_NONE`, `PUSH_BOOL b` | pushes a constant |
| `LOAD_LOCAL s`, `STORE_LOCAL s` | reads or writes a local slot |
| `LOAD_GLOBAL n`, `STORE_GLOBAL n` | reads or writes a global, by name |
| `LOAD_CAPTURE i`, `LOAD_SELF` | reads what the closure captured, or the running function |
| `MAKE_CLOSURE f captures` | makes a function value of function `f` |
| `MAKE_LIST n` | pops `n` values, pushes a list |
| `CALL n`, `TAIL_CALL n`, `RETURN` | calls, calls in place of the caller, returns |
| `JUMP a`, `JUMP_IF_FALSE a`, `JUMP_IF_TRUE a`, `CHECK_BOOL` | control flow on bools |
| `UNARY op`, `BINARY op` | operators |
| `INDEX`, `SLICE`, `SET_INDEX` | lists and strings |
| `ELEMENTS`, `FOR_NEXT list counter exit` | `for` loops |
| `POP` | drops the top of the stack |
