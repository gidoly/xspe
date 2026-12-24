# The EBNF parser generator

One parser generator for every front end of xcc: C first, Rust and C++
later. `defgrammar` reads a grammar in EBNF when it is expanded, checks
that LL(k) decides it, and expands to recursive-descent functions in the
static subset ([docs/lisp.md](../../../docs/lisp.md#the-static-subset)).
ctil lowers those functions to C with the rest of xcc. The maintainer chose
this design on 2026-12-17: LL(k) with named predicates, not GLR tables and
not PEG.

| File | What it does |
| --- | --- |
| `package.lisp` | The package `ebnf` |
| `read.lisp` | The EBNF text into rules |
| `first.lisp` | FIRST-k and FOLLOW-k sets, the decisions, left recursion and empty loops |
| `emit.lisp` | `defgrammar`, `grammar-problems` and `grammar-report` |

## The syntax

The syntax is that of ISO/IEC 14977: `rule = alternatives ;`, with `|`,
`[ ]`, `{ }`, `( )` and `(* comments *)`. The commas between the items of
a sequence are optional. The additions:

| Form | Meaning |
| --- | --- |
| `IDENT` | A token class of the lexer: a name with no lower-case letter |
| `"x"` or `'x'` | A literal token of the lexer |
| `a / b` | An ordered choice: try `a`, then `b` if `a` fails, from the same state |
| `[ x ]!` and `{ x }!` | Greedy: on a conflict with what follows, take `x` (the dangling `else`) |
| `? name ?` | A predicate: the call `(name)` must give 1. At the front of an alternative, it is part of the decision |
| `< name >` | An action: the call `(name)`. It consumes nothing |
| `rule @memo = ...` | The rule keeps its result for each state, for an ordered choice |
| `~ x` | An open sequence: lookahead does not choose it. It is taken when its front predicate gives 1, or, as the last alternative of `\|`, when no earlier one is taken |
| `^ name ^` | An error exit, after `~`: the call `(name)` says what was wanted, and the match fails |
| `a { @left L : x : y }` | Left-associative infix operators (below) |

## Precedence levels

`rule = a { @left L : x : y } b ;` reads the infix operators of `L`. `L`
gives the levels from the loosest to the tightest, parted by `;`, and each
level names its operator tokens. After each operator the parser calls `x`,
reads the rule again with the tighter levels only as the right operand, and
calls `y`. `b` ends each operand. One function climbs all the levels, so
one level costs no extra stack frame. The analyses read the braces as the
equal repetition, so an operator in two levels is a conflict. `@left`
stands once in a rule, in its top sequence.

The `:locals` option gives a rule its variables. An action that is a macro
reads and sets them.

## The decisions

Each `|`, `[ ]` and `{ }` is a decision. The lookahead of an alternative is
FIRST-k of the alternative, followed by what comes after it at that place
in the rule, then FOLLOW-k of the rule. The generator uses the smallest k,
up to the grammar's `:k`, that separates the alternatives. These are the
only ways to settle an overlap:

- A predicate at the front of the earlier alternative. The alternatives
  are tested in the order of the text.
- `!` after `]` or `}`: the body wins.
- An ordered choice `/` in place of `|`.

`defgrammar` refuses each other overlap, with the rule, the alternatives
and the tokens. It also refuses left recursion, a `{ }` whose body can
consume nothing, an unknown rule and a token that is not in `:tokens` or
`:literals`. `grammar-problems` gives the same list as strings, for tests.

## The parser

Each rule R becomes the function `P-R`, which gives 1 when it matched and 0
when it did not. The grammar gives the lexer's functions: `:peek`, `:next`
and `:fail`, and `:mark` and `:reset` for `/` and `@memo`. `@memo` also
needs `:result` and `:replay`. A mismatch calls `(fail ID)`. `ID` is a set
of the expected kinds, which `P-EXPECTED-COUNT` and `P-EXPECTED-AT` read.
The head of `emit.lisp` lists the options.

`tests/xcc/ebnfgram.lisp` holds small grammars of each kind.
`tests/xcc/ebnf.lisp` runs them in the evaluator (`xcc_ebnf`), and
`tests/xcc/ebnflow.lisp` lowers them to C (`lower_ebnf`).

## Not done

- When a decision with k above 1 fails, `:fail` gets only the first tokens
  of the alternatives, at the place of the decision. It does not get the
  token after the longest match.
- The grammar is a string in the form (`:text`). A grammar file needs a
  path that ctil can find, through `--set`.
