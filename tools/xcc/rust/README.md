# The Rust front end: parser, checker and borrow checker

Rust, **edition 2024**, after the Rust Reference [RUSTREF](../../../docs/refs.md).
It parses, resolves names, checks types and checks borrows, and it lowers a
part of what it checks through the shared IR ([ir.md](../ir.md)). There is no
macro expansion.
Everything is in the static subset
([docs/lisp.md](../../../docs/lisp.md#the-static-subset)).

| File | What it does |
| --- | --- |
| `package.lisp` | The package `xcc.rust` |
| `lex.lisp` | UTF-8 bytes to tokens, and the reasons of the refusals |
| `tree.lisp` | The tree (a structure of arrays), and the grammar's predicates and actions |
| `gram.lisp` | The grammar, for [the generator](../ebnf/README.md), LL(2) |
| `parse.lisp` | `rs-parse`, the report and `rs-dump` |
| `sem.lisp` | The checker's reasons, with rustc's codes, and names |
| `types.lisp` | Hash-consed types, type variables and unification |
| `resolve.lisp` | The module tree, `use`, visibility |
| `sig.lisp` | Signatures, generic parameters, bounds, written types |
| `solve.lisp` | Trait obligations, projections and method lookup |
| `expr.lisp` | Expressions, statements, coercions |
| `pat.lisp` | Patterns, default binding modes, exhaustiveness |
| `core.lisp` | `core` as Rust text, from [src/lib/libcore](../../../src/lib/libcore/README.md) |
| `region.lisp` | Lifetimes: written types, signatures, variance, implied outlives |
| `mir.lisp` | The flow graph: locals, places, statements, region constraints |
| `build.lisp` | From the typed tree to the flow graph |
| `flow.lisp` | Initialisation and moves, liveness, regions |
| `borrow.lisp` | Loans, conflicts, and the borrow check of each function |
| `konst.lisp` | Arithmetic on constants that rustc's deny lints may refuse |
| `check.lisp` | Bodies, constants, items and impls as a whole; `rs-check` |
| `toir.lisp` | From the flow graph to the shared IR |

The caller puts the source in `*src*` and its length in `*nsrc*`. `rs-parse`
gives `+rs-ok+` with the file's node in `*root*`, `+rs-refused+` with `*why*`
and `*why-pos*`, or `+rs-syntax+` with `*fail-pos*` and `*fail-id*`.
`rs-report` writes one line: `ok`, or the line, the column and the reason.

**Rule: xcc compiles no `.rs` file that the borrow checker did not pass.**

## Programs

`xcc -o OUT FILE.rs` and `xcc --exe OUT FILE.rs tools/xcc/libc/*.c` take one
`.rs` file, the crate. It can be linked with C files; C's start calls its
`fn main()`, and a function of an `extern` block is a C function of that name
(`putchar`). The meaning is that of `rustc -C overflow-checks=on
-C panic=abort`: a panic ends the program. It ends with status 134 and runs
no handler, as `abort` of xcc's library does; rustc's program ends by
SIGABRT, and no message is printed.

Lowered: the functions and inherent methods that `main` reaches, with no type
parameters; `bool`, `char`, integers to 64 bits (`usize` and `isize` are 64),
references and raw pointers to sized types, `fn` pointers, tuples, structs,
enums, arrays; `if`, `match` (literals, ranges, constants, variants, guards),
`while`, `loop`, `break`, `continue`, `return`; checked arithmetic, shifts and
array indexing; casts between integers, `char`, pointers and enums without
fields.

Refused by name (`line:column: not lowered:`), among others: `for`, generic
functions, trait methods, calls of `core`, operators on types that are not
primitives, floating point, 128-bit integers, slices and `str`, statics,
promoted constants (`&5`), constants that are not literals, `impl Drop`, more
than 8 parameters, and aggregates to or from an `extern` function. A panic
needs no unwinding, and there is no other.

Not checked: stack overflow. rustc's program stops at its guard page; this one
has no such check.

The arguments that the deny lints of rustc may refuse are refused as before
(`konst.lisp`), also where rustc takes them.

## The checker

`rs-check` parses and checks the source in `*src*`, one crate, checked as a
library. It stops at the first reason. `rs-check-report` writes one line.

| Result | Meaning |
| --- | --- |
| `+ck-ok+` | `typed and borrow checked` |
| `+ck-error+` | `error Ennnn:`, a rule that the program breaks, with rustc's code; `error:` with no code for a deny lint |
| `+ck-refused+` | `not checked:`, something that this checker does not do yet |
| `+ck-syntax+` | `rs-parse` did not take it |

A thing that the checker cannot check is refused by name. The aim is that rustc
takes each program that gets `+ck-ok+`. One body is
checked in source order, as rustc infers: a field or a method needs its
receiver's type at that point.

Checked: inline modules, `use` with groups, globs, `self`, `super` and `crate`,
visibility; `bool`, `char`, `str`, numbers, tuples, arrays, slices,
references, raw pointers, `fn` pointers and items; structs, enums, `type`
aliases, `const`, `static`, `extern` blocks, `unsafe`; all expressions below;
patterns with default binding modes and exhaustiveness; generic types and
functions, lifetimes' names and elision; traits with type parameters, default
methods and supertraits, inherent and trait impls, overlap, bounds and method
lookup.

Refused by name, among others: macros and attributes that change the program,
files of modules, `std`, what `core` has and libcore does not declare (also an
operator or a method of it on a type that is not the crate's), closures,
indexing with a range, `dyn`, `impl Trait`, associated constants in traits, const generics,
generic associated types, `<T as Trait>` in an expression, `const fn`,
constant expressions beyond literals and names, `async`,
`where` bounds on a type that is not a parameter, slice patterns, or-patterns
that bind, and `let` without a value whose pattern is not one name.

## The borrow checker

After the types, `borrowck-crate` checks each function of the source, in the
way of rustc's checker on MIR [RUSTCDEV](../../../docs/refs.md). Core's bodies
are not checked: a call takes their signatures.

1. `build.lisp` makes blocks of statements. A statement is a point. It names
   places (a local and its fields, dereferences, variants and elements), and
   it records which regions must outlive which.
2. `flow.lisp` finds the places that may hold nothing at each point (E0381,
   E0382, E0384, E0507, E0508), the locals that are live, and each region as
   the set of points and universal ends that it holds.
3. `borrow.lisp` follows each loan while its region holds the point, and
   compares each access with it (E0499, E0502, E0503, E0505, E0506, E0515,
   E0597, E0716). A two-phase borrow (a method's `&mut` receiver, a `&mut`
   that a coercion of an argument borrows again) counts as shared until its
   call.

No type of the checked subset has a destructor (`Drop` is not declared), so
the end of a scope only ends the storage of its locals.

The signatures give the universal regions: lifetime parameters, elided
lifetimes, what the types of the parameters imply, and `'a: 'b`.

It refuses by name what it does not follow, among others: a lifetime written
in an expression's generic arguments, a function pointer type that borrows, a
borrow through an associated type, a lifetime through a type alias, a bound
`T: 'a`, an impl method whose lifetimes differ from the trait's, a binding
inside a binding, a guard with a binding that moves, a guard that changes the
matched place, and arithmetic on constants that may panic (rustc's deny lints;
this refuses more than rustc does).

Lifetimes of a program that rustc and this checker both refuse can get another
code: E0621 is reported as `lifetime may not live long enough`, and some E0597
as E0515.

The check is sound only as far as it was tested. `tests/xcc/rust/borrow.lisp`
holds programs that were compared with rustc 1.100.1; a program that rustc
refuses and this checker takes is a bug.

## What lowering reads

Lowering infers nothing again. `rs-check` keeps these after it ends:

| Where | What |
| --- | --- |
| `*nt*` of a node | Its type, with no variables left |
| `*nr*` of a path, method call or field | A local (`+res-local+` and its number) or a definition |
| `*na*` of a node | The dereferences (low 8 bits), then `&`, `&mut`, unsizing, function item to pointer, reference to raw pointer (`+ad-...+`) |
| `*ng*`, `*ns*` of a node | The generic arguments and `Self` of an instantiation: the input of monomorphisation |
| `*lc-ty*`, `*lc-flags*`, `*lc-node*` | Each local's type, `mut` and by-reference binding |
| `*df-type*`, `*df-discr*` | Each item's signature or type; each variant's discriminant |

Lowering must also find the impl for a trait method from `*ns*` and `*ng*`,
choose the drop order, expand a `match` to tests, and stop a polymorphic
recursion, which the checker does not.

## Associated types

A trait declares `type X;`, with bounds, and each impl of it gives the type. A
projection is written `T::X`, `Self::X`, `<T as Trait>::X` or `<T>::X`, and a
bound can fix it (`Trait<X = u8>`) or bound it (`Trait<X: Clone>`). `norm`
(solve.lisp) replaces a projection by what a bound in scope says, else by what
the one impl says. On a parameter with no such bound it stays a type of its own.

Refused: generic associated types, a `where` clause on one, a supertrait's
associated type whose trait has generic parameters, a projection of a projection
that only a `where` clause bounds, and `<T as Trait>::item` in an expression. A
trait that no program here can satisfy can differ from rustc in the code of the
error.

## `core`

`core` is declared in Lisp ([src/lib/libcore](../../../src/lib/libcore/README.md))
and built into the checker, as a module that only `core::` and the prelude
reach. `rs-check` parses and checks it one time, before the first source, with
its bodies. Its text is at the end of `*src*`. Its tree and tables stay, and
each source adds after them. The next check takes off what a source added. A
source that would reach core's text is refused. The checker knows these items
of it:

| Item | What the checker does with it |
| --- | --- |
| `Copy`, `Clone` | Tuples, arrays and functions have them by their parts; `[x; n]`; E0204 |
| `PartialEq`, `Eq`, `PartialOrd`, `Ord` | `==` and `<` on what is no primitive |
| `Option`, `Result`, `From` | `?`, with the conversion of the error |
| `Iterator`, `IntoIterator` | `for`; arrays and borrowed slices give their elements without an impl |
| `Range` and its kin | `a..b`, `a..=b`, `a..`, `..b`, `..` |
| `Add` to `Rem`, the bit and shift traits, `Neg`, `Not`, the compound ones | An operator on what is no primitive |

The operators of two primitive values are typed as the language's own. libcore
declares no operator impl that takes a reference: a program that needs one
(`&a + &b`) is refused.

A method that a declared trait has and libcore does not (the `:missing` names:
most of `Iterator`) is refused by name.

The orphan rules hold for the traits and types of `core`. The real `core` has
more impls than libcore declares (most of `From`, comparisons of arrays and
references). Where one of them could make the program right, the checker refuses
it and does not report an error. Still to declare:

| Item | Needed by |
| --- | --- |
| `Deref`, `Index`, `Drop` | Autoderef, `[]`, drops |
| `Fn`, `FnMut`, `FnOnce` | Closures |
| `Sized`, `Send`, `Sync`, `Default`, `Debug`, `CStr`, the macros | Bounds, `c"..."`, printing |

## Known gaps of the checker

- No macro expansion.
- The deny lints give a refusal, not rustc's error.
- A few errors have another code than rustc's: an outer local or generic used
  in an inner `fn` (E0425, E0412 for E0434, E0401), and `Trait::f()` with no
  `Self` (E0282 for E0790).
  A method whose impl's bounds do not hold is E0277 (E0599).

## The tree

A node has a kind (`+n-...+`), flags (`+fl-...+`), its first token and the
token after its last one, an operator's token, and its children. A leaf is
`ident`, `lifetime`, `lit`, `doc` or `inner-doc`; its text is its token's.
A `tt` node is the token trees of a macro or an attribute, as a range of
tokens. An outer attribute and what it is on are the children of an
`attributed` node. A name alone in a pattern is a `pat-path`: name resolution
says whether it binds or names a constant.

## What LL(k) does not decide, and how it is decided

The generator refuses these, so each has a predicate (`? p ?`), a greedy
`]!`, or tokens cut differently. No rule uses the ordered choice `/`, so the
parser never backtracks.

| Place | Decision |
| --- | --- |
| `>>` closes two generic lists | `<` `>` `&` `\|` are tokens of one character, each marked when the next one touches it. The grammar joins them (`>>`, `<=`, `&&`, `\|=`). `as u32 <= x` compares |
| A block-like expression that starts a statement ends it, unless `.` or `?` follows | An action marks the statement as ended; each operator's loop asks `cont`. A macro with braces does the same, but not as a match arm's body |
| No struct literal in the head of `if`, `while`, `match`, `for` | A context flag, which each bracket clears and puts back (`struct-ok`) |
| `let` chains | `let` is an operand of `&&` only inside a condition or a guard (`let-here`); a node above an `&&` chain that holds a `let` is refused |
| An item or an expression at a statement's start (`const {`, `unsafe {`, `async {`, `union`, `macro_rules`, `safe`) | `item-start` and `fn-ahead` look at up to 6 tokens |
| `impl <T>` or `impl <T as Tr>::X` | `impl-generics`, the rule that rustc uses; the same for `where <` |
| `a::<T>` against `a < b`; `::` before another segment | `turbofish`, `more-seg`, `colon-args`, `type-args` |
| `Item = T` or `Item: B` among generic arguments | The type is parsed, then `=` or `:` makes it a binding; it must be one plain segment |
| `+` in bounds, with a trailing `+` | `more-bound` |
| `::`, `!`, `(` after a type; `(` after `.name`; `mut` after `&`; `else` | Greedy `]!` and `}!`, as rustc takes them |
| `'&' [ raw const ]` | `raw-ref` |
| Token trees | A hand loop (`skip-trees`) that balances the delimiters, not grammar rules |
| `t.0.1` | The lexer reads digits only after a `.` |

## What is refused

Each refusal names its reason and its place; nothing is skipped. Among them:

- Unstable features: `const` traits, impls, bounds and closures, `impl(...)`
  restrictions, specialization, negative impls, auto traits, trait aliases,
  extern types, `super let`, `f16`, `f128`, and each reserved keyword
  (`macro`, `try`, `gen`, `box`, `yield`, ...).
- **Non-ASCII identifiers.** rustc takes them. xcc has no XID tables yet.
- What rustc's parser takes and a later pass refuses: a body or a value that is
  missing or not allowed, a visibility in a trait or a trait impl, a bad
  literal suffix, a bare `A + B` type, `...` patterns, a variadic in a
  definition, an unknown fragment specifier.
- Nesting deeper than 512 rules (`+depth-cap+`), about 256 parentheses.

## Known gaps

The grammar refuses these, which rustc's parser takes, with a plain syntax
error: `&..x` and `&..` (a range with no start as the operand of `&`), and
`impl <'a + Tr>::X` (a bare trait object in a qualified path). It takes one
thing that rustc refuses: an operator after `..if c {} else {}` at the start
of a statement.

It does not check what rustc checks after parsing beyond the list above, for
example `..` two times in one tuple pattern, a `pub` enum variant, or the
repetitions of a macro's matcher (`$( )` needs `*`, `+` or `?`).

## Tests

`tests/xcc/rust/`: `xcc_rust_parse` (a tree for each production),
`xcc_rust_refuse` (each refusal and each recursion's cap) and `lower_xcc_rust`
(the parser lowered to C). For the checker: `xcc_rust_accept` (programs with
their inferred types), `xcc_rust_reject` (errors and refusals),
`xcc_rust_borrow` (the borrow checker's verdicts) and
`lower_xcc_rust_check` (the checker lowered to C).

When they were written, the sources of `accept.lisp` and the errors of
`reject.lisp` were compared with rustc 1.100.1 by hand: it takes each accepted
one and refuses each error. This is not a test.

One measurement, not a test, against the sources of rust 1.100.1
(`20ddd01716a8`, MIT or Apache-2.0, not in the tree), with
`rustc -Z parse-crate-root-only` as the oracle:

| Files | rustc parses | Of those, this parser | rustc refuses | Of those, this parser refuses |
| --- | --- | --- | --- | --- |
| `library/**.rs` (2024) | 2024 | 1776 (87.8%) | 0 | - |
| `tests/ui/parser/**.rs` (920) | 222 | 162 (73.0%) | 698 | 696 |

In `library/`, each of the 248 files that is refused uses an unstable feature
or a compiler intrinsic with no body.
