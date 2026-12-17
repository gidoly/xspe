# Scaffolds from ScarletNX's Sail: SM53, SM86 and A64

## Index

* [What is generated and what is written by hand](#what-is-generated-and-what-is-written-by-hand)
* [How sailscaf reads Sail](#how-sailscaf-reads-sail)
* [Mapping, per source](#mapping-per-source)
* [Primitives the core vocabulary does not have](#primitives-the-core-vocabulary-does-not-have)
* [Decisions (the contributor's answers)](#decisions-the-contributors-answers)
* [The prototype](#the-prototype)
* [The normalized vocabulary](#the-normalized-vocabulary)
* [Floating point](#floating-point)
* [A64](#a64)
* [Open questions](#open-questions)
* [A64 on x86-64: the gap](#a64-on-x86-64-the-gap)

ScarletNX keeps three instruction sets in Sail: A64 (sail-arm's model, cut
to the instructions it recompiles, `src/common/cpu/aarch64/sail/a64.sail`
with its fixups `nx.sail`), and the Switch GPU's SM53 and SM86
(`src/nx/gpu/shader/sail/`). This note says how xspe gets
`src/isa/sm53`, `src/isa/nvsass` and `src/isa/a64` from them.

## What is generated and what is written by hand

The converter, `tools/sailscaf`, makes **scaffolds**, not semantics:

* `gen/enc.lisp`, committed and regenerated: one `def<isa>enc` per
  encoding, a `definsn` encoding string. This is data, as isagen's rv64.lisp's
  `opcodes.lisp` is ([isa.md](isa.md), "Generating from a specification").
* `gen/stubs.lisp`, not loaded: one `def<isa>` per encoding, with the Sail
  of the instruction as a comment and `(todo)` as the body.

A person copies a stub into the ISA's semantics and writes the body in the
core vocabulary, in the PowerPC's style (`src/isa/ppc/alu.lisp`): ISA-local
macros for operands and tails, core forms for the meaning (`wrap`, `sext`,
`carry-out`, `add-overflow`, `b2i`, `mem-read`). The core gets no
high-level forms: no `AddWithCarry`, no `DecodeBitMasks`. Flags are writes
of their own, which symexec drops when nothing reads them.

Why not translate the bodies: Sail's helpers are polymorphic in width
(`bits('datasize)`), use tuples, mutable locals, loops and `undefined`, and
reach the whole architecture (sail-arm's A64 helpers call into exception
levels, the MMU and the debug state). A mechanical translation gives either
calls (opaque to isel) or huge inlined bodies that isel cannot match. The
GPU Sail is also not a full specification: it calls the translator's own
functions (`IntegerAdd`, `Right`, `GbufPointer`), whose meaning is C.

## How sailscaf reads Sail

It reuses ScarletNX's `tools/sailgen` front end: `parse.c` and `sailgen.h`
are copied unchanged (GPL-3.0-or-later, C99-clean), with the four helpers of
its `main.c` in `support.c`. The parse is the one sailgen uses for all three
Sail sources, so it reads them as they are.

On the parse, sailscaf walks each root's function once per encoding:

* The roots file (`sm53.roots`: `op FN OPCODE...`) gives each `execute_FN`
  and its encodings; `Form()` is the encoding's place on that line (SM53),
  or the ALU form at bits 9-11 (SM86, as its Sail defines it).
* The walk keeps the constants it knows: literals, `Form()`, and the
  arguments of a function the Sail defines, which it walks with them bound.
  An `if` on a constant keeps one branch. So `RightOf(Form())` of the
  register form names only `rb`.
* Each `Field(lo, n)` with constant arguments is a field. `Dst`, `RegA`,
  `RegB` and `Right(kind)` are the operand fields, as ScarletNX's decoder
  reads them; SM86's `SrcBits(A|B|C|Second)` and its modifiers are the
  operand fields of the form (`sm86_decode.c`). The names file names them.
* A function with no body (a `val`) is a primitive of the translator. The
  stub lists the ones each encoding reaches.

The encoding string is the decode file's fixed opcode bits, the guard
predicate (`pred:3 pred-not:1`, at 16 on SM53 and 12 on SM86), then the fields, first come first served; a
field that overlaps one already placed stays unnamed, and the stub says
`(bit-field insn lo n)` for it. Bits no one reads are `.`.

## Mapping, per source

| Sail | xspe |
|---|---|
| a decode clause, or a roots `op` line's opcode | one `definsn` (an encoding with the size fields fixed: A64's `sf`, `size`, `Q` as separate instructions, so that each body has one width) |
| `Field(lo, n)`, a decode clause's `Slice(__opcode, lo, n)` | a field `name:n` of the encoding string |
| `bits('N)` with `'N` from a field | the definsn for each value; the body uses `(wrap N ...)` with a constant N |
| a register read or write (`X_read`, `R_read`, `V_read`) | the ISA's `(gpr n)`, `set-gpr`, `(vreg n)` macros |
| `PSTATE.N` ... `V`, CC | state slots, written beside the result |
| `undefined`, `UNKNOWN` | ScarletNX's choice (`nx.sail`: zeros), said in the file's header |
| a helper (`AddWithCarry`, `ShiftReg`, `DecodeBitMasks`, `Logic`) | written into the body by hand from core forms, or an ISA-local macro |
| a `val` with no body (`Mem_read`, `FPAdd`, `IntegerAdd`) | a core primitive if the meaning is primitive (below), else the body by hand |

A64's decode clauses already give the encodings in Sail
(`__DecodeA64_*` patterns: bit lists with `bitzero`, `bitone` and `_`, and
`Slice(__opcode, lo, n)` for each field). sailscaf's A64 mode reads them
from the clauses instead of a decode file, and walks the decode function
for the field names. SM86's words are 128 bits (`defisa sm86 :width 128`)
and its decode file gives the opcode's low bits and an operand form; its
Sail reads operands through `SrcBits(A|B|C)`, which sailscaf names by form,
as `Right` for SM53.

## Primitives the core vocabulary does not have

For SM53 and SM86 (the host is SPIR-V):

| Need | Why |
|---|---|
| f32 arithmetic with a rounding mode (`.RN .RM .RP .RZ`) and flush to zero | FADD, FMUL, FFMA have the mode in the word; CL floats round to nearest only |
| f16 arithmetic, f16x2 lanes | HADD2, HFMA2, HSET2 |
| approximate functions (MUFU: rcp, rsq, sin, cos, ex2, lg2) | the hardware's results are not IEEE; SPIR-V's GLSL.std are not exact either. A primitive with no exact meaning, which matches only itself |
| warp operations (SHFL, VOTE, BAR) | a thread's semantics alone cannot say them: a warp state |
| texture and surface operations | the abstract graphics state (`gfx.lisp`) or `defhost`s |

For A64 (the Switch 2's CPU: ARMv8.2-A and later features that it has):

| Need | Why |
|---|---|
| 64-bit guest addresses | `mem-read` takes 32-bit addresses; RV64 wraps them, which A64 code cannot accept |
| FP with FPCR: rounding mode, FZ, FZ16, DN, and the FPSR flags (IOC DZC OFC UFC IXC IDC) as outputs | `fadd` and the rest round by RMode and flush by FZ; the flags are cumulative state that code reads. PowerPC does this in ISA-local integer soft float (`sfp.lisp`), which isel cannot match to a host's FP |
| f16 arithmetic (FEAT_FP16) | the Switch 2 has it; the core has f16 conversions only |
| FP to integer with saturation and a rounding mode; round to integral | FCVTZS, FCVTAS, FRINTx |
| the exclusive monitor: load exclusive (mark), store exclusive (status) | LDXR, STXR, LDAXP, STXP: a host interface, not a formula |
| atomic read-modify-write and compare and swap (FEAT_LSE) | LDADD, SWP, CAS, CASP: one primitive with the operation as an argument |
| memory order: acquire load, release store, the barrier kinds | LDAR, STLR, LDAPR (FEAT_LRCPC), DMB, DSB, ISB |
| a host counter | CNTVCT_EL0 (a `defhost`) |
| carry-less multiply | PMULL, and CRC32 without loops (symexec does no loops) |
| bit reverse | RBIT (and CLS through `clz`) |
| little-endian lane order | the core numbers lanes big-endian; A64 lane 0 is the least significant. An ISA-local index helper, or a core variant |
| a trap to the system | SVC, BRK, UDF: `exc` plus the immediate, as `sc` does |

EL0 system registers (TPIDR_EL0, TPIDRRO_EL0, FPCR, FPSR, DCZID_EL0,
CTR_EL0, CNTFRQ_EL0) are state slots, not primitives.

## Decisions (the contributor's answers)

* **No pin.** The description goes its own way from ScarletNX's Sail after
  the scaffold. `gen/enc.lisp` and `gen/stubs.lisp` are committed; a rerun
  of sailscaf (`XSPE_SCARLETNX_DIR`, targets `sm53-regen`, `sm86-regen`)
  rewrites the encodings and writes stubs only where no stubs file is.
* **Readable fields.** The names files (`tools/sailscaf/sm53.names`,
  `sm86.names`) give the manual's names (scarletnx.github.io/manual: Rd,
  Ra, Rb, pred, pred.not, cbuf.bank, cbuf.offset, imm, imm.sign, p, q, x,
  with `-` for `.`), else the word of the Sail's comment (`.CC (47)` is
  `cc`). A line `+KEY lo:n name` adds a field that the Sail does not read
  and the translator's C does (LDG's `.E` at 45).
* **One warp.** SM53's and SM86's state is one warp of 32 lanes
  (`+WARP+`). A body is one lane's semantics; the step runs it for each
  active lane (exec.lisp); only the warp instructions read other lanes.
  Each `state.lisp` says where the width is used.
* **FP.** ISA-local soft float in the style of `src/isa/ppc/sfp.lisp`,
  which the transpiler lowers to host floats where they agree. The FP rows
  of the table above stay needs of the ISAs, not core forms.
* **A64 scope.** Everything the Switch 2's CPU has.

## The prototype

Branch `a64-from-sail`:

* `src/isa/sm53`: 252 encodings, 60 forms written by hand: the integer
  group (IADD, IADD32I, IADD3, LOP, LOP32I, LOP3, ISETP, ISET, IMNMX, SHL,
  SHR, BFE, BFI, ISCADD, ISCADD32I, POPC, FLO), the moves (MOV, MOV32I,
  SEL) and the loads and stores (LDG, STG, LDS, STS, LDL, STL, LDC).
  `sm53_sem` checks them on values from the manual's operations, and the
  warp step's mask and guard.
* `src/isa/nvsass` (SM86): 355 encodings (each ALU instruction once for each of its
  operand forms), the warp's state and step; no semantics. `sm86_enc`
  checks that the scaffold loads and each encoding fixes its opcode.

What the prototype showed:

* The Sail names only the bits the translator reads; the names file adds
  the ones its C reads (LDG's `.E`, ISETP's comparison at 49).
* Some `Field`s have a place that is not constant for a form
  (`sm53_float.sail` 375 and 378, `sm86.sail` 490); sailscaf reports them.
* A `match` on an enum (SM86's `FArith(OpFADD)`) is walked in every case,
  so FADD's scaffold names FMUL's scale too. Folding enum constants would
  remove it.
* The core's `sext` takes a constant width; BFE's run-time width is
  written out (`bits-s`, src/isa/sm53/int.lisp).
* The register forms leave the constant forms' bits as `.`, so a field the
  manual gives but the Sail ignores is invisible to the decoder. The
  manual is the check.

## The normalized vocabulary

SM53 and SM86 follow docs/norm.md: the state is one lane (`defregs`,
`defexceptions`, `defcontrol`, `defmem`), the warp a struct of 32 lanes
and the shared state globals. sailscaf writes the encodings as before,
and each stub names the norm form of every primitive its Sail calls
(`R_read: (reg gpr n)`). Each ISA's README
lists its helpers that have no core form (the candidates).

## Floating point

SM53's FP group (src/isa/sm53/fpu.lisp) is written on docs/float.md's
primitives with Maxwell's rules around them. The Sail leaves the rounding
fields and some FTZ bits to the translator's C or ignores them; the names
file adds them where Mesa's GM107 emitter (MIT) places them. MUFU is not
written: its approximations have no primitive. `sm53_fp` and
`lower_sm53fp` check 101 edge cases, evaluated and lowered.

## A64

`tools/sailscaf --a64` reads the decode clauses of `a64.sail` (with
`nx.sail` as an overlay) for the roots of `a64.roots`: each clause's fixed
bits and its `Slice(__opcode, lo, n)` fields give one encoding, two where
`sf` is free (`-32`, `-64`). A field the clause fixes in part stays
unnamed, and its stub says so. Two decode functions of one name are told
apart by the last words of their names (`ldr-imm-gen-pre-idx`). The stubs
hold the decode and execute functions and the norm form of each primitive
they reach. The integer data-processing group is written by hand
(src/isa/a64/int.lisp); src/isa/a64/README.md lists the primitives the
core cannot express yet.

## Open questions

1. SM53 bodies that wait on another part: FP (soft float, sfp.lisp's
   style), MUFU (no exact meaning), textures (the graphics state), warp
   instructions and divergence (SSY, SYNC, BRA in a warp).
2. A64: the exact FEAT_* list of the Switch 2's CPU, for the filter of the
   decode clauses.

## A64 on x86-64: the gap

The decision is that A64 neither stays in the interpreter nor gets a
hand-written pair: the generic matcher and the recompiler's core must cover
it from the descriptions (design.md, "Pairs", "Zero cost"). Measured on
branch `nx-base`: pair.lisp's DEFINSN front (`insn-pair-result`,
`guest-assumptions`, `cover-strategy`) on the `:x86` host table, with the
fields static (`*static-p*`, `*field-widths*`). Of the 280 A64 encodings
with semantics, 131 write one register or memory; for none is the general
case covered. 50 get a plan, but only for their register-31 constants; the
other 149 have several writes (NZCV with a result), branch, or are system
instructions. What stands between the descriptions and native A64:

1. **The guest front for the x86-64 table is the PowerPC's.** `ppcx86.lisp`
   (`ppu-front`, `ppu-effects`, `ppu-guards`, `*ppu-slots*`,
   `ppu-uwidth-leaf`, the memory model) puts a PPU expression in the
   `:x86` table's terms. pair.lisp does that only for a DEFINSN host
   (`insn-host`: RV64, MIPS). A front made from `defregs`, `defcontrol` and
   `defmem` for any DEFINSN guest on any host table is the first piece.
2. **Register 31.** A64's 31 is XZR in some operand places and the SP in
   others. The description writes the zero register as `(if (= n 31) 0
   (reg gpr n))` through a gensym (`xreg`), so `guest-register-fields`
   misses rd, rn and rm in most instructions: no assumptions, no guards.
   A norm form for a zero register by operand place (docs/norm.md, topic
   1) is needed, not a pair rule.
3. **Memory.** The `:x86` table's memory is the flat space (`:address-width
   32`, `[membase + addr32]`, rec's `rec-x86-mem`). A64's accesses are the
   wide space's (`wmem-read`, the address taken to 39 bits). The table, the
   prover's memory and the emitter need the wide space as a second memory:
   `[wbase + (addr & mask)]`, or `[wbase + addr]` with a guard.
4. **Several writes.** NZCV with a result (ADDS, SUBS, ANDS), the
   conditional compares and the post- and pre-indexed accesses write two
   things; the generic front covers one write. The PPU's CR0 and XER use
   ppcx86's own carry and flag pairs.
5. **The recompiler's glue is per pair.** `src/rec/ppcx86m.lisp` (the
   register map) and `ppcx86.lisp` (emitters from `ppu-x86-tilings`, state
   offsets from the `ppu` struct, `rec_step`, `host-code-run`, `rec-run`,
   which instructions end a block) can be made from `defisa`, `defregs`,
   `defcontrol` and the executor. The block table and the code addresses
   are 32-bit (`*rec-entry*`, `u32` pcs); A64's pcs are 39-bit.
6. **Atomics.** The exclusives compare with plain accesses (ldst.lisp); a
   host-thread run needs a compare-and-swap host primitive, which isel can
   then map to `LOCK CMPXCHG`.

None of this is in a pair file: items 1, 3, 4 and 5 are generic isel and
rec work, item 2 is a norm form, item 6 a core primitive. meta.md's P3
(regions, dead flags) and P4 (traces, load-time discovery) come after.
