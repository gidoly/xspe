# The shared IR of xcc

xcc takes several front ends: C now, C++23 next, then Rust and ALGOL. They meet in one typed IR that lowers to the
C bitcode of `src/isa/cbc`. The maintainer's condition: the IR costs nothing when xcc or its output runs.

## What the IR is

The IR is a vocabulary, not a data structure. `src/ir.lisp` declares each operation once:

```lisp
(defir ir-lt ((signed :flag) (w :w) d a b) ("lts" "ltu") "D = 1 if A < B"
  (word (:pick signed +o-lts+ +o-ltu+) w d a b))
```

The declaration gives the operands and their classes (the typing), the cbc instructions the lowering can emit,
and the lowering itself (the template). `defir` makes a macro, so a front end's `(ir-lt (= sg 1) w d a b)` is the
word it names, put in place when xcc is built. No IR object exists when xcc runs, no operation is looked up and
no language is tested. A larger operation (a block copy, a switch, checked arithmetic) is a function of the same
layer, written with the operations.

A constant operand outside its class (a float of 16 bits) stops the build (`tests/xcc/err_ir.lisp`). An operand
that is known only when xcc runs is the front end's to check: the IR makes no test then. `tests/xcc/ir.lisp`
prints the vocabulary and names each instruction of cbc that no operation declares. `tail` is the only one: the
optimizer makes it (`src/opttail.lisp`).

## Layers

| Layer | Files | Knows |
| --- | --- | --- |
| Front end (C) | `parse.lisp` and its parts, `lctype.lisp`, `lexpr.lisp`, `lstmt.lisp`, `linl.lisp`, `lreg.lisp`, `lobj.lisp` | the language: its types, conversions, names, built-ins and refusals |
| IR | `ir.lisp`, `irconv.lisp`, `irmem.lisp`, `irflow.lisp`, `irint.lisp`, `iratom.lisp`, `ircall.lisp` | widths, classes, signs, blocks, labels, the calling convention |
| Words | `lower.lisp`, `lout.lisp` | the encoding, big frames, labels and their offsets, listings, images |
| Optimizers | `opt.lisp`, `optframe.lisp`, `opttail.lisp` | cbc words, whatever language made them |

A front end names no opcode and calls no emitter (`tests/xcc/irseam.cmake`).

## Types, values and memory

* A value is in a virtual register. The front end numbers them: the value at depth d is in r(16 + d).
* A scalar type is a class (integer, float, truth value) and a width code: 0 to 3 for 8 to 64 bits, 2 or 3 for
  binary32 or binary64. Signedness belongs to the operation, not to the type.
* A pointer is an integer of the target's pointer width.
* An aggregate is a block: a size and an alignment (`ir-copy`, `ir-zero`). The IR has no struct, array, class or
  enum type. Layout is the front end's, because C, C++ and Rust lay out differently.
* A frame place comes from `ir-frame-alloc`. Blocks end their places by setting `floc` back.
* Conversions are `ir-convert`, from class, width and sign to class, width and sign. Promotions and the usual
  arithmetic conversions are C's and stay in the C front end.

## Calls

One convention serves every front end, so that the languages call each other (README.md, "The lowering"):
arguments in r0 to r7, the rest in an area that r9 names, an aggregate result at the address in r8. The IR has
`ir-call-label`, `ir-call-reg`, `ir-call-host`, `ir-sys`, the two ends of a function (`ir-prologue`,
`ir-epilogue`) and what a call keeps (`ir-keep-across`, `ir-bring-back`). Placing the arguments is still in the
front end, because an argument's kind (a promoted variadic one, a copy the callee owns) is the language's.

## What the later languages need

| Need | How it is said with this IR |
| --- | --- |
| C++ classes | blocks and offsets; layout, base conversions and names are the front end's |
| Virtual calls | two `ir-load` (the table, the entry), then `ir-call-reg`; the tables are static data |
| Templates, generics | resolved in the front end; the IR has none |
| Destructors, Rust drops | calls that the front end writes on each normal way out of a scope |
| Moves | `ir-copy`; a drop flag is an 8-bit object |
| Tagged unions, `match` | a load of the tag, then `ir-switch-begin`, `ir-switch-add`, `ir-switch-dispatch` |
| Checked arithmetic, bit counts | `ir-overflow`, `ir-bits`, `ir-bswap` |
| ALGOL nested functions | the static link is a first argument that the front end adds |
| ALGOL call by name | a thunk is a function and an environment's address: `ir-call-reg`, the address as an argument |

## Left out for now

* **Unwinding.** No landing pads and no unwind tables. C++ exceptions and Rust's unwinding panic need them: a
  table in the image, a lookup in the C library and edges that the optimizers keep. See the choice below.
* **Values of its own.** The IR has no SSA values and no register allocator. The C front end keeps objects in
  registers by its own analysis of the C tree (`lreg.lisp`), and inlines from the tree (`linl.lisp`). A second
  front end has neither. See the choice below.
* **Static data.** `lobj.lisp` still places objects and writes initialisers from C types. Bytes and relocations
  belong in the IR, with COMDAT folding for templates, when C++ needs them.
* **Argument placement, `setjmp`, `va_list`** are in the C front end, written with IR operations.
* **Vectors, 128-bit values, `long double`, big-endian targets.** xcc refuses them today.
* **Debug types.** Only source lines.

## For the maintainer

Unwinding, before C++ starts:

* (a) Tables, with no cost on the path that does not throw. Recommended: the two others cost run time.
* (b) A flag that each call returns and the caller tests.
* (c) `setjmp` at each `try` and each object with a destructor.

Values, before the second front end:

* (a) Keep value slots. Each front end allocates its own objects' registers.
* (b) Give the IR virtual registers and move `lreg.lisp`'s allocation below it, from the words or from a list of
  uses that each front end gives. Recommended. It changes xcc's output, so it is its own change, with its own
  measurements.
