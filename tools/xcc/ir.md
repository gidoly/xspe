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
| IR | `ir.lisp`, `irconv.lisp`, `irmem.lisp`, `irflow.lisp`, `irint.lisp`, `iratom.lisp`, `ircall.lisp`, `irreg.lisp`, `irdata.lisp`, `irunwind.lisp` | widths, classes, signs, blocks, labels, the calling convention, the image, unwinding |
| Words | `lower.lisp`, `lout.lisp` | the encoding, big frames, labels and their offsets, listings, images |
| Optimizers | `opt.lisp`, `optframe.lisp`, `opttail.lisp` | cbc words, whatever language made them |

A front end names no opcode, calls no emitter and reaches into no allocator table (`tests/xcc/irseam.cmake`).

## Types, values and memory

* A temporary is in a register that the front end numbers: the value at depth d is in r(16 + d).
* An object that can live in a register has a virtual register (see below).
* A scalar type is a class (integer, float, truth value) and a width code: 0 to 3 for 8 to 64 bits, 2 or 3 for
  binary32 or binary64. Signedness belongs to the operation, not to the type.
* A pointer is an integer of the target's pointer width.
* An aggregate is a block: a size and an alignment (`ir-copy`, `ir-zero`). The IR has no struct, array, class or
  enum type. Layout is the front end's, because C, C++ and Rust lay out differently.
* A frame place comes from `ir-frame-alloc`. Blocks end their places by setting `floc` back.
* Conversions are `ir-convert`, from class, width and sign to class, width and sign. Promotions and the usual
  arithmetic conversions are C's and stay in the C front end.

## Objects in virtual registers

`irreg.lisp` allocates registers for every front end. A front end numbers its objects (virtual registers), and walks
a function in the order its code will run:

| Say | With |
| --- | --- |
| a function starts | `ir-ra-begin`, then `ir-vreg-param` for each parameter that can have a register |
| a new position | `ir-ra-tick` |
| an object starts to live, takes its first value, is used | `ir-vreg-live`, `ir-vreg-init`, `ir-vreg-use` |
| a loop ends | `ir-ra-loop` with the position it started at |
| labels and jumps (first a scan, then the walk) | `ir-ra-scan-label`, `ir-ra-scan-goto`, `ir-ra-label`, `ir-ra-goto` |
| a call whose callee has the same registers | `ir-ra-call` |
| the walk ends | `ir-ra-allocate` |

Then `ir-vreg-reg` gives an object's register (0 for none), `ir-do-live` the objects that a call must keep, and
`ir-saved-mask` the callee-saved registers that the function uses. The loop depth gives the weights; live ranges,
their extension over loops and backward jumps, the ranking and the packing are the allocator's.

The machine's facts are declared in `ir.lisp`: the number and width of cbc's registers (compared with
`src/isa/cbc` by `tests/xcc/irseam.cmake`), the object registers and the callee-saved ones. The allocator, the
prologue and the optimizers take them from there. cbc has one register class. A target with several (the address,
data and index registers of the CDC 6600) needs a class on each virtual register and a pass for each class.

The front end says which objects may have a register: C refuses one whose address is taken, a volatile one, and one
wider than a register.

## Calls

One convention serves every front end, so that the languages call each other (README.md, "The lowering"):
arguments in r0 to r7, the rest in an area that r9 names, an aggregate result at the address in r8. Its facts are
the ABI `xcc` of `src/core/abi.lisp`: `ir.lisp` reads them and states none.

A front end says which values are arguments and results. `ircall.lisp` places them:

| Side | Say | With |
| --- | --- | --- |
| Caller | the area of the arguments that have no register | `ir-args-area`, `ir-slot-bytes`, then `ir-arg-word` or `ir-arg-block` for each |
| Caller | what a call keeps | `ir-keep-across`, `ir-bring-back` |
| Caller | the arguments just before the call, then the call | `ir-pass-args`, then `ir-call-label`, `ir-call-reg` or `ir-call-host` |
| Callee | where parameter i is | `ir-param` |
| Callee | the address of an aggregate result, of the variable arguments | `ir-save-result`, `ir-save-va`, `ir-va-start` |
| Callee | the result | `ir-return-value`, `ir-return-block` |
| Both | the two ends of a function, a system call | `ir-prologue`, `ir-epilogue`, `ir-sys-values` |

What an argument is stays the language's: its promotions and conversions, which arguments are named, and the copy
of a named aggregate that the callee owns. A front end names no register of the convention
(`tests/xcc/irseam.cmake`).

## Static data

`irdata.lisp` lays the image out: the code, the data, the thread blocks' initial values, then bytes that start as
zeros. A front end says what each object is and what its bytes are:

| Say | With |
| --- | --- |
| an object with static storage, a blob, a thread-local object | `ir-data-place`, `ir-data-copy`, `ir-tls-place` |
| its bytes: an integer, the bits of a float, an address | `ir-data-put` |
| an address | `ir-code-address`, `ir-data-address`, `ir-zeroed-address` |
| a constructor | `ir-ctor-add`, then `ir-ctors-fill` when the labels are known |
| a function or an object of the host | `ir-host-function`, `ir-host-object` |
| the image | `ir-image-reset`, `ir-code-sized`, `ir-image-check`, `ir-image-layout` |

The image is absolute, so an address is a number in it and the IR has no relocations. An initialiser's constant
expression, and its order by position, are the language's.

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

* **SSA values and inlining.** The IR has none. C inlines from its tree (`linl.lisp`).
* **Temporaries** are not allocated: they are the front end's stack of registers.
* **COMDAT folding** of templates' objects and functions. All units are lowered as one program, so a front end that
  gives one name to equal instances defines each once.
* **`setjmp`** is in the C front end, written with IR operations.
* **Vectors, 128-bit values, `long double`, big-endian targets.** xcc refuses them today.
* **Debug types.** Only source lines.

## Unwinding

The maintainer's decision: how a stack unwinds is a fact of the ABI, not of the IR. xcc's targets go down to
machines with words and ones' complement (the CDC 6600), where no table format or unwinder exists. So the IR says
only what must happen, and a front end never names a table, a personality routine or a flag:

| Say | With |
| --- | --- |
| a region with a cleanup or a handler, whose landing pad is a label | `ir-region-begin`, `ir-region-end` |
| the landing pad starts | `ir-pad`, with 16 bytes of the frame for what was raised |
| a handler's filter, the value raised | `ir-pad-match`, `ir-pad-value` |
| go on unwinding | `ir-resume` |
| raise an identity and a word | `ir-raise` |
| the unwind edge of a call | `ir-call-back` (in place of `ir-bring-back`), `ir-call-away` for one that never returns |
| a function's exit, and that no caller of it takes an unwind over | `ir-exit-new`, `ir-exit-here`, `ir-outermost` |

A filter is an identity that is only compared, and a handler of everything makes no comparison. A front end with a
richer rule (C++ base classes) takes every unwind, tests in its own code and resumes. There is one phase: the
cleanups of a frame run before an outer frame is asked, so an unwind that nothing takes has run them. It ends the
program with status 134.

The C front end writes the edge of each call, because a C frame can be between a raise and its handler. In an image
where no front end raises or catches, these operations write no word. The first region or raise starts the first
pass again, so that each call of the image has its edge.

An ABI declares its realisation as `:unwind` in its `defabi`. An ABI that declares none is refused.

| `:unwind` | ABIs | The path that does not unwind |
| --- | --- | --- |
| `:tables` | `sysv-x86-64` | no instruction |
| `:flag` | each other ABI, and the CDC 6600's | a load and a branch for each call |

`:flag` is what xcc has for an ABI without its own tables here. It does not say that the platform has no tables.

An ABI changes to `:tables` when xcc has its tables (Windows' tables, ARM's EHABI). The realisations assume no
byte addresses and no two's complement of a front end: a flag is a truth value and a filter an identity.

`xcc --native -fexceptions --exe` for `sysv-x86-64` has a second realisation, the host's: see "Native images"
below. The rest of this section is the bitcode's.

The tables are xcc's own, for the bitcode's frames, in the image's data: for each call its return address, the
caller's landing and the caller's exit. They are not the `.eh_frame` and LSDA of the Itanium ABI: a cbc frame is no
frame of the host, and the host's unwinder cannot walk it. A frame with no landing leaves by its own epilogue, so
the tables hold no register or frame description. A landing puts back the objects that the call kept in the frame.
A foreign unwinder cannot unwind these frames, and these tables cannot unwind a host's frames (`hcall`).

Gaps of the tables realisation, because the optimizers do not see its unwind edges (they learn them later):

* A function with a landing pad is not optimised.
* In an image that unwinds, the exit of each function is pinned, so tail calls, constant sinking and local
  colouring are off.

### Native images

With `-fexceptions`, cbcaot makes each bitcode call a host call, and the image gets the host's tables
(`.eh_frame` and `.gcc_except_table`, src/rec/aoteh.lisp) with GCC's C personality, `__gcc_personality_v0`
[ITANIUMEH] [LSB-EH]. A C++ exception or a forced unwind (`pthread_exit`, cancellation) of a host function that
the image calls runs the image's cleanups and goes on into the host. There are two phases here: the host's
unwinder decides.

| IR | Native image |
| --- | --- |
| a call inside a region | a call-site record with its landing stub |
| `ir-pad` | the exception object, from the result register |
| `ir-resume` | a branch to the enclosing pad, or `_Unwind_Resume` |
| `ir-raise`, `ir-pad-match` | refused |

The runtime (`cbc_aot_call`, built with `-fexceptions`) puts the thread's bitcode state back when an unwind
leaves a call into the image. An object that unwinds needs that runtime: its link fails with another one.

Refused: another target or ABI, `-c`, a link by xcc, `setjmp`, and `cbcaot --exec` or `--format=coff`.

Limits:

* A deep recursion raises. No frame is dropped, so a call tests the thread's native stack and, past its limit,
  raises a foreign exception (class `CBCAOTSO`): the cleanups run, and a C++ `catch (...)` takes it. One that
  nothing takes runs the cleanups too and ends the process: `cbcaot: native stack overflow`. A stack that is not
  the thread's own (a signal's, a coroutine's) is not tested, nor are a constructor's calls. The bitcode's own
  stack has no test: a large frame can fault there first.
* An unwind ends at a frame without a table: a call that the blocks make into the runtime for one instruction,
  and a function that `__xspe_cc__` entered.
* The tables are for calls only. A signal handler cannot unwind from an arbitrary instruction.
* `longjmp` of the host through the image runs no cleanup.
* A thread is the host's (`pthread_create` of the host): cbcaot refuses the runtime's own thread calls in an
  image that the host enters.
