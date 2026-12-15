# The meta-recompiler

## Index

* [A general recompiler](#a-general-recompiler)
* [The model](#the-model)
* [Build time: synthesising translation rules](#build-time-synthesising-translation-rules)
  * [Specifications](#specifications)
  * [The search](#the-search)
  * [Costs and the building CPU](#costs-and-the-building-cpu)
  * [Proofs](#proofs)
  * [Rule cache](#rule-cache)
* [Run time: an RVSDG per region](#run-time-an-rvsdg-per-region)
  * [Base tokens and per-pair extensions](#base-tokens-and-per-pair-extensions)
  * [Passes](#passes)
  * [Build time pays, run time does not (src/isel/grv.lisp)](#build-time-pays-run-time-does-not-srciselgrvlisp)
  * [Compile-time budget](#compile-time-budget)
* [Lightening ctil and isel](#lightening-ctil-and-isel)
* [Plan and measurements](#plan-and-measurements)
* [Prior work](#prior-work)
* [Open problems](#open-problems)

xspe does not contain a recompiler written by hand. It contains
**behaviour descriptions** of ISAs (`src/isa`) and of machines (`src/sys`).
**ctil**, together with the build-time Lisp in `src/isel`, **statically
analyses** those descriptions and **generates** a recompiler from guest ISA
A to host ISA B, in C. Every ISA is written in the same core primitives
(`src/core`: `wrap`, `sext`, `ldb`, `+`, `logand`, `ash`, `mem-read`, ...),
so the generator can treat every pair the same way. This document is the
design of that generator ("meta"): how translation rules are found and
proved at build time, how the generated recompiler optimises guest regions
at run time, what ctil can shed because every ISA shares the primitives,
and the plan with its measurements.

"Transpiler" here never means "run the Lisp description in C". It means
statically analysing the description to produce a recompiler. The
interpreter that ctil also lowers is the fallback and the reference.

## A general recompiler

**The build never looks at a game.** The generated recompiler is a "PS3
recompiler", not a "BLES02219 recompiler". Its rules (single
instructions, fused sequences, region optimisations) come from the
descriptions alone: the guest's semantics, the host's semantics, the host
cost model and the building CPU's features. Games and test programs (BLES02219
SA, the autotests, `rec_bench`) **measure** the effect of a rule set. They
never select rules. Fusion candidates in particular are chosen from the
semantics ("Sequences" below), not from a profile.

**At run time, the generated recompiler does analyse executables**, ahead
of execution:

1. **Load-time analysis.** When the loader maps an executable (an ELF or
   SELF, later each PRX), the recompiler discovers its code statically:
   * entry points;
   * function descriptors (OPDs) and the TOC [PPC64ELF], and symbols where
     present;
   * direct branch targets, followed transitively;
   * jump tables, recognised by the generic pattern "bounded index, load,
     indirect branch" from the semantics, not by per-game patterns.

   It forms **regions** from what it found: blocks, then superblocks
   (single-entry, multiple exits), later traces. It builds and optimises an
   RVSDG for each region and translates eagerly into the code cache: AOT
   style, which is what the kit's AOT design ([design.md](design.md)) asks
   for.
2. **Run-time discovery stays** for code the analysis missed: indirect
   branches to unseen targets, self-modifying or generated code (the
   invalidation of [rec.md](rec.md), "Next"), PRX modules loaded later.
   Such a target is translated when it is first reached, as today.
3. **A persistent cache.** Translations are position-dependent but
   deterministic: the same executable bytes, rule set and build always
   give the same host code. The cache can therefore be written to disk,
   keyed by the executable's hash (and each PRX's), the rule-set hash and
   the build's identity. A later run maps the cached code instead of
   translating again. Guest code that changed (a hash mismatch per region)
   is translated afresh.

**Per-title amendments (opt-in).** A per-title layer may add rules or
hints keyed by title ID (the `TITLE_ID` of PARAM.SFO), for example:
* a fused sequence that only one game's compiler emits;
* a known jump-table shape;
* a region boundary.

It is loaded only when asked: a build option, or a file named on the
command line. It is never part of the default build. Every amendment rule
is proved like a default one; a hint can change speed, never results. The
default build without amendments is what every measurement reports.

## The model

```
  src/isa/<guest>  ─┐   semantics in the core primitives
  src/isa/<host>   ─┤   (encodings, semantics, cost model, CPU features)
  src/core         ─┘
         │
         ▼   build time: ctil --eval over src/isel (static analysis, Lisp)
  ┌───────────────────────────────────────────────────────────────┐
  │ symexec: what each instruction writes, as expressions          │
  │ synthesis: e-graph saturation, tiling, CEGIS, MCMC             │
  │ proofs: SAT (integers), derivation (floats)                    │
  │ rule set: single ops, sequences, RVSDG extensions, cost tables │
  └───────────────────────────────────────────────────────────────┘
         │   cached per (guest, host, cost model, CPU features)
         ▼   ctil --emit (lowering to C99)
  generated recompiler (src/rec + generated tables), in the emulator:
    load-time analysis → regions → RVSDG (base tokens)
      → dead-state elimination, CSE, folding
      → fusion: base subgraphs → the pair's extension tokens (synthesized rules)
      → register allocation (fixed map) → emission → code cache
```

Two halves, with a hard line between them:

| | Build time (ctil, `src/isel`) | Run time (generated, `src/rec`) |
|---|---|---|
| Language | full Common Lisp, in ctil's evaluator, with ctil's C primitives where speed needs it (the SAT solver) | the static subset, lowered to C99 |
| Input | the descriptions | guest code |
| Work | search and proof, may take seconds | table lookups and linear passes, microseconds per region |
| Output | rules and tables, closed and finite | host code |

**Zero cost.** Everything that depends on the pair, the cost model or the
CPU's features is resolved at build time. The generated recompiler has a
closed set of node kinds and rules for its one pair. It has no run-time
dispatch on guest or host kind, only `switch` statements over the node
kinds the build fixed.

## Build time: synthesising translation rules

### Specifications

A **rule** says: this guest pattern computes the same as this host program.
Both sides are expressions over the core primitives, with:
* inputs: guest registers `(:reg r)`, state slots, instruction fields,
  memory;
* outputs: registers, slots, memory bytes;
* guards: tests on fields under which the rule holds, decided when the
  guest instruction is translated (the instruction's fields are constants
  by then).

Specifications come from `symexec` ([isel.md](isel.md)), which runs a
semantics body symbolically to find what it writes.

* **Single operations:** each guest instruction, under its field
  assumptions and their variants, with every write (GPR, CR, XER, memory).
* **Sequences (fusion candidates):** short guest sequences whose
  composition is worth a rule. They are chosen **generically, from the
  semantics**, never from a profile:
  * dataflow-connected sequences of bounded size (2, later 3) where the
    second instruction reads state the first writes;
  * in particular, state producers and their consumers: an instruction
    that writes CR, XER.CA or another slot that some instruction's
    semantics read (compare → conditional branch, add/sub-with-carry
    chains, record forms → branch);
  * load → operation, operation → store (the host's memory operands);
  * immediate-forming pairs whose fields compose (`addis` + `addi`,
    `addis` + load with displacement).

  A sequence's specification is the composition of the members' writes:
  the second reads the first's outputs. It is ranked by what synthesis can
  prove and by what the cost model saves over the members' separate
  rules. A pair whose saving is zero is not kept.

### The search

The search finds, for each specification, the cheapest host program under
the build's cost model that the prover accepts. The search may be
heuristic, the result may not: **every rule is proved** before it is kept.
So rewrites, normal forms and enumerations only steer the search, and
they need not be trusted.

1. **E-graph saturation** [EGG21] [TATE09] over the core primitives. The
   guest expression is put into an e-graph and saturated with the axioms:
   * the `defrewrite` identities of `tile.lisp`;
   * the core algebra (commutativity, associativity, distributivity,
     shifts as multiplications, de Morgan, `wrap` and `sext` absorption,
     rotate and mask forms);
   * each axiom proved by SAT at the widths used.

   Saturation stops at a node or round limit. The classes then hold every
   spelling of the guest's value the axioms reach. This replaces the
   hand-written normalisers of `match.lisp` (`simp`, `strip-mod`,
   `bit-canon`) as the way to make "equal values look equal".
2. **Tiling the e-graph.** The cost-optimal cover of the root class by
   host tiles [BURS88] [AGT89], each class's best tile chosen over all its
   members: tiling over an e-graph instead of one tree. This rediscovers
   today's coverings, and finds those whose guest spelling differed from
   the host's.
3. **CEGIS** [SKETCH06] [GJTV11] over the host catalogue, for what the
   tiles do not cover as written:
   * bottom-up enumeration of host programs (DAGs of catalogue forms over
     guest inputs, field terms and earlier results), cheapest first under
     the cost model;
   * values with the same signature on the current inputs merged
     (observational equivalence), keeping the cheapest;
   * holes: immediates, masks, shift counts, solved by SAT over the
     counterexample set, as ucas's `cf_synth.c` does [UCAS]. Where a hole
     must depend on the instruction's fields (`rlwinm`'s mask), its
     candidates are the guest's own field-only subterms, which the
     emitter computes at translation time. GF(2) linear algebra solves
     affine holes (bit permutations, `pshufb`-like tables) when the
     catalogue has such forms;
   * a host form whose immediate picks the function it computes
     (VPTERNLOGD's truth table) is a hole too, where the cover cannot
     reach it: for a vector write dearer than the threshold, each of its
     bitwise subterms over up to three values is offered to the form, the
     immediate solved by CEGIS and the whole plan proved, kept only when
     cheaper (`src/isel/port.lisp`, `PORT-IMM-IMPROVE`; #485);
   * a candidate that matches the spec on every input in the set goes to
     the prover. A counterexample joins the set; a proof makes a rule.
4. **Stochastic search** (MCMC) [STOKE13], for longer programs the
   enumeration cannot reach:
   * Metropolis–Hastings over straight-line host programs;
   * cost = the Hamming distance to the spec on the inputs + the cost
     model's price;
   * starting from today's covering, so it can only improve it;
   * like ucas's `stoch.c` [UCAS], a zero-distance program is only a
     candidate, which the prover then checks;
   * the chains are independent: each is a kernel of the engine
     `src/isel/stokecore.lisp` (one chain for each index), which runs on
     the CPU until ctil's kernel dispatch can run it on the GPU too.
5. **Guards from case splits.** A test on fields alone in the guest
   (`(if (<= mb me) ...)` in `rlwinm`) splits the specification: each
   branch is synthesised under its assumption, and the test becomes the
   rule's guard. So `rlwinm` with a contiguous mask in the low word and
   `rlwinm` with a wrapped mask may get different host programs.

**Where it stands** (2026-12-01, Ryzen 5 7500F, `ctil --eval`):
* **E-graph** (`egraph.lisp`, `ppcx86e.lisp`): each PPU write the tree
  cover handles, saturated (4 rounds, 1500 nodes at most) and tiled over
  its classes, gives 170 of the tree cover's 187 variants at equal cost,
  8 cheaper (addic, addic., andc twice, bclr twice, bcctr twice; all
  proved), 1 dearer (rldicl), 8 lost (mulld., extsb., extsh., extsw., slw
  and srw twice) and none new, in 210 s. rlwinm's write saturates in about
  0.3 s. Every axiom is proved by SAT (`isel_egraph`) for operands of any
  width, or for those of the widths it declares: a `defrewrite` with
  `:widths ((var w) ...)` holds only where each var fits in w bits, and the
  cover and the saturation apply it only where the operand's `uwidth` (a
  class's width bound in the e-graph) proves that. An axiom that holds only
  for narrow operands and does not say so fails the test
  (`carry-out-compare` did, and gave wrong plans for x86's AF:
  `isel_x86af`).
* **CEGIS** (`synth.lisp`, `ppcx86s.lisp`): of the 255 PPU instructions
  without a plan, 11 get one, 26 variants, all proved against the PPU
  semantics: cntlzw (LZCNT r32) and cntlzw. (its CR0 from SAR and ANDN,
  found against counterexamples), mulhwu and mulhw (MOV r32 or MOVSXD,
  IMUL, SHR or SAR), mulhd and mulhdu (IMUL's or MUL's RDX), and adde,
  addme, addze, subfe, subfme, subfze with their OE and Rc variants (BT
  puts XER.CA in CF, ADC adds it, SETB and SETO give CA and OV). The last
  two families use the x86 layer's tiles for the search
  (`x86-search-tiles`: carry pairs, results in implicit registers), which
  the recompiler cannot emit yet. The run takes 1821 s on an i3-5005U
  (565 s on the Ryzen for the first three before those tiles); 219
  instructions end in under a second (no integer value, a quotient, state
  no leaf stands for).

**Emergence.** No rule names a guest or host instruction. There is no
"if rlwinm with sh = 0 then AND" anywhere. A host form appears in a rule
because the cost model prices it lowest among the proved programs:
* fused forms (`ANDN`, `BEXTR`, `RORX`, `SHLX`, `LEA` with scale, a load
  as a memory operand);
* `MOVBE`;
* `PEXT` and `PDEP` (and `VPTERNLOG` where the CPU has it).

A recogniser may only **seed** the search with a starting point; the
result must still win on cost and pass the prover.

### Costs and the building CPU

Prices come from the build's cost model ([cost.md](cost.md)). The host
catalogue is limited to the building CPU's features: the native branch
makes them build-time facts (`33f9c87`, "the building CPU's x86 features
as build-time facts"). A form the CPU lacks (AVX-512 on the i5-9400) is
absent from the search. So two builds on different CPUs may get
different, equally proved, rule sets.

Two refinements of the price, both from ucas [UCAS]:
* the throughput/latency mix of a block (`x86mca.c`);
* fusions the model declares (`fuse.c`).

They come later. Today a program's price is the sum of its forms' prices
(`cost-units`).

### Proofs

**Integers: SAT.** `src/isel/prove.lisp` bit-blasts both sides into an
and-inverter graph and asks a CDCL solver [GRASP99] [CHAFF01] whether they
can differ. The graph and the solver are the engine `src/isel/satcore.lisp`
(ctil.md, "Engines"), after ucas's `sat.c` and `nodesat.c` [UCAS].
* **Integers** are exact, not machine words: a value is a sign-extended
  vector of literals, so `(- x)`, `lognot`, comparisons and right shifts are
  exact on negatives. An operation computes only the low bits its consumer
  needs (under `(wrap 64 ...)` a product is 64 bits wide). A shift by a
  count of either sign is built both ways, and its shift up needs a bound:
  a consumer's width, or a count of 8 bits at most. A count that is the
  negation of a value never negative (a host's shift down writes `(- (logand
  c 31))`) shifts down only, so it needs neither.
* **Sums and products** are built in one order and grouping, nested ones
  flattened, from their operands' shortest vectors: `a * b` and `b * a`,
  `(a + b) + c` and `a + (b + c)` are one circuit, and a product of two
  32-bit signed values is 64 bits with its sign above, as a host's 64-bit
  product read as signed. Two multipliers that differ only in operand order
  are hard for CDCL: such a proof ran 69 to 153 s into the conflict budget
  and came back unknown; it now needs no conflict.
* **Registers** of each file are inputs, `(:reg r)` of the pair's width and
  a register of another file, `(:rf F n)` (the PowerPC pair's `(:fpr f)`
  is `(:rf fpr f)`), of the width the ISA declares; two fields with equal
  numbers name one register of the file (Ackermann's constraints again),
  and a GPR is never an FPR.
* **Memory** is a function from addresses to bytes. Each byte read is a
  fresh input, and Ackermann's constraints (equal addresses give equal
  bytes) keep every counterexample a real memory. A store is the list of
  its bytes and their addresses, so big- and little-endian stores compare
  directly.
* **The guest side** is the expression `symexec` extracts from the guest's
  semantics, before `simp` and the pair's memory model.
* **The host side** is the plan's forms composed, each operand as the
  machine holds it: a register `(wrap 64 x)`, an immediate its encoded
  bits, sign-extended where the encoding says so.

So the normalisers and the memory model (big-endian guest bytes against
`MOVBE` and `[r9 + addr]`) are proved too, not assumed. What stays trusted
is `symexec`, the Tseitin encoding and the solver. A DRUP certificate
checker, as in ucas's `sat.c`, would remove the last two (open problem 2).

**Floats: derivation.** IEEE operations are not bit-blasted at build time
(ucas's `fpsat.c` shows how, and it is a later step). A float rule is
proved by one of:
* **identity of operations:** guest and host compute the same IEEE
  operation in the same format and rounding mode, with the same operand
  order where it matters, and the same handling of NaN, denormals and
  exceptions. The proof is that both sides reduce to the same core float
  primitive (`f32+` ...) applied to equal operands, which the integer
  prover shows for the operands;
* **exact cases:**
  * results that are exact in the target format (a conversion to a wider
    format, a multiplication by a power of two without overflow or
    underflow, negation and absolute value as sign-bit operations);
  * Sterbenz's lemma (x − y exact when y/2 ≤ x ≤ 2y);
  * identities with no condition (`src/isel/fexact.lisp`): an operation
    whose rounding mode is a value (PowerPC's FPSCR[RN]) is the choice
    among it in each mode the value can give; an operation's inexact flag
    is set exactly when its results toward +infinity and toward -infinity
    differ and are not both zeros, which a host form with a static
    rounding and no flags can compute; NaN tests and a quieted NaN are
    bit operations.

  These are proved with an IEEE error model argument written down with
  the rule;
* otherwise the rule is **not proved**. It may still be used with random
  and edge-value sampling as a labelled secondary check
  (`verify-*`, which stays for that), and the report counts it apart.

Today no CPU pair covers float instructions; the RSX → SPIR-V programs
([shade.md](shade.md)) are float code checked on samples and on the GPU,
and are "not proved" in this sense.

**Results** (2026-12-01, Ryzen 5 7500F, `ctil --eval`):

| Pair | Coverings | Proved | Refuted | Unsupported | Solver and blasting time |
|---|---|---|---|---|---|
| PowerPC → x86-64 (`ppcx86p.lisp`) | 187 variants of 121 instructions | 187 | 0 | 0 | 6.7 s (mullw, mulld with oe = 1: 0.3 s each) |
| SPU → SPIR-V (`spuspvp.lisp`) | 24 | 24 | 0 | 0 | 0.07 s |
| RV64 → RV64 (`pair.lisp`, `tests/isel/proverv.lisp`) | 9 | 9 | 0 | 0 | 0.07 s |

A PPU variant is proved write by write (each GPR, state slot and store)
under its guards, with the register fields free: two register fields
with equal values name one register (Ackermann's constraints on the
register file, as on memory), so guards such as `(/= ra rt)` and the
`(RA|0)` forms are proved, not assumed. A static choice of a plan is an
`if` on fields. The variant's own register numbers are never needed
(the report counts variants that would need them as "pinned": none).

`tests/isel/prove.lisp` also checks the bit-blaster against CL on 164
operation instances, proves or refutes a set of identities, and refutes
wrong plans (add's for subf, rlwinm's for rlwimi) (isel_prove,
isel_prove_rv64).

### Rule cache

A rule set is a pure function of:
* the guest description;
* the host description;
* the cost model;
* the CPU feature set;
* the synthesis limits.

It is cached under a key hashing those inputs. A build whose key matches
reads the rules (and their proofs' summaries) instead of searching again;
any change to a description invalidates exactly the rules whose
specifications or catalogue changed. The cache is never committed: it is the
build's search cache, outside the tree ([isel.md](isel.md), "The search cache").

## Run time: an RVSDG per region

The generated recompiler represents each guest region as a **Regionalized
Value State Dependence Graph** [RVSDG20]:
* nodes are operations;
* edges are values;
* side effects are ordered by explicit **state edges**;
* control is structured into regions: γ (decision), θ (tail-controlled
  loop), λ (function), δ (global), φ (recursion).

It suits a recompiler because the guest's implicit state (flags, carry,
memory) becomes explicit edges that ordinary dead-code elimination and
CSE can see through.

### Base tokens and per-pair extensions

The node set is layered:

* **The base set**, shared by every generated recompiler. It is small,
  because it is the core primitives:
  * `const`;
  * `wrap`, `sext`, `ldb`/`dpb` (bit fields);
  * `add`, `sub`, `mul`, `mulh`;
  * `and`, `or`, `xor`, `not`;
  * shifts and rotates;
  * `eq`, `lt`, `ult`;
  * `b2i`, `select`;
  * `clz`, `popcnt`;
  * `load` and `store` with a memory state edge;
  * `slot-read` and `slot-write` with a state edge per slot (CR fields,
    XER.CA/OV/SO, FPSCR, LR, CTR ...);
  * `call` (the interpreter fallback, an HLE thunk) with all state edges;
  * the regions γ, θ, λ.

  These are the forms `symexec` produces, so building the graph from
  guest instructions is mechanical: each instruction's writes become
  nodes, its reads take the latest value or state edge.
* **Per-pair extensions**, generated at build time for one (guest, host)
  combination, closer to that host. On PowerPC → x86-64, for example:
  * an `add` that also yields CF/ZF/SF/OF (a flag-producing ALU node);
  * `op r, [r9 + addr]` (a fused memory operand);
  * `movbe-load` and `movbe-store`;
  * `cmp-jcc`;
  * PPC CR-field nodes and rotate-and-mask nodes, where the guest benefits.

  An extension is a node kind whose meaning is a subgraph of base tokens.
  It comes out of the same synthesis and is **proved equal to that
  subgraph**. Its host code is the synthesized host program.

Lowering runs base → extended → host:
1. normalisation and optimisation (dead-state elimination, CSE, folding)
   work on base tokens, the same code for every pair;
2. fusion rewrites base subgraphs into extension tokens by the
   synthesized rules;
3. emission is a `switch` over the extension tokens and the remaining
   base tokens.

The node set of a build is closed and known at build time, so a new pair
adds only its extensions and its emission table; the base set and the
passes stay shared.

### Passes

Run-time passes, in order, all linear or near-linear in the region's size:

1. **Construction** from the region's guest instructions: decode, then each
   instruction's generated "builder" (from its symexec writes) adds base
   nodes. A guest register read takes the current value node (SSA by
   construction: no φ inside a block, γ/θ joins for superblocks and loops).
2. **Dead-state elimination.** A state write (CR0 by a record form,
   XER.CA, CR fields of a compare) with no reader before the next write of
   the same slot, and not live at the region's exit, is removed with every
   node only it used. Most flag computations die. Liveness at exits is
   "live" for unknown successors, and comes from the successor's entry
   summary when the successor is in the region set (load-time analysis
   makes those available).
3. **CSE and folding.** Hash-consing of nodes (the same operation on the
   same inputs is one node, as in the AIG). Constants fold through the
   base tokens' semantics, generated from the core primitives.
4. **Fusion.** The synthesized multi-node rules are compiled at build time
   into a matcher automaton over base tokens (tree patterns rooted at a
   node kind, so a `switch` on the root's kind, then fixed child tests).
   Each region node is tried bottom-up: linear in the node count. A
   pattern's interior nodes must have no other users, unless the rule
   produces them too (a flag-producing `add` also gives the sum).
5. **Register allocation** with the fixed map of [rec.md](rec.md):
   * `r9` the guest memory base (page table), `r10` the runtime pointer;
   * `r11`–`r15` the region's hot guest GPRs;
   * `xmm0` pinned scratch, `xmm1`–`xmm15` hot vector registers;
   * the rest scratch.

   Values that do not live across a host call get scratch registers by
   linear scan over the scheduled nodes. Host flags are a register class
   of one: a flag-producing node and its consumer must be adjacent, or the
   flag is materialised (`SETcc`).
6. **Emission** through the generated encoders (`x86-emit`, from the SDM).

### Build time pays, run time does not (src/isel/grv.lisp)

The run-time graph is `src/isel/grv.lisp`, one layer for every back end: the GPU's first (i915's EU,
then Mali, Adreno, CUDA, DXIL, DXBC, each with its own node set instead of SPIR-V), the CPU's P3 later.
Every decision that can be made when the kit is built is made then:

| Build time (ctil writes it as tables and switches) | Run time (linear passes that look them up) |
|---|---|
| the node kinds of the build (`defgrv-kind`: operands, type, meaning in core's vocabulary, node set), each a number | construction: a node is a kind, a type, an immediate and up to three operands, found in an open-addressed hash table when an equal one exists (CSE) |
| each kind's fold on constants (a `case` whose arms are the kinds' meanings) | folding when a node's operands are constants: one lookup |
| each kind's uniformity rule, whether it has effects (a byte a kind) | dead nodes (one backward sweep), uniform values (one forward sweep) |
| to come: the rewrite and fusion rules, proved by SAT; the cost, scheduling and register tables | to come: fusion by the rules' matcher, allocation, emission |

The nodes are arrays of one field each (kind, type, flags, immediate, first operand, operand count,
region), their ids integers, their operands one array, all an arena that `grv-reset` empties: nothing
allocated a node. `grv_bench` (tests/isel/grvbench.lisp, lowered; 2000 graphs of 1295 nodes, half of
the nodes found already made) measured 26 ns a node made for construction, dead nodes and uniformity on
fbsd-srv's i5-9400 (2026-12-09), against the budget of 1 us a guest instruction below; 29 ns with the
regions' checks in the passes.

The regions are γ and θ nodes that own their regions (a region is the run of nodes made between its
opening and closing, so node order stays topological and a region is a range of it). A region's nodes
read the values around it directly; memory is a state value per binding, and a barrier or an atomic
takes and gives every state. Uniformity: a γ on a predicate that is not uniform has outputs that are not;
a θ's carried value is uniform when its initial value, its next value and the loop's predicate are, found
by sweeping the body again while a flag falls (at most one sweep more per carried value).

### Compile-time budget

"Doesn't skip a beat": the recompiler must translate fast enough that a
newly reached region never stalls a frame, and load-time translation of a
whole executable must take seconds, not minutes. Targets:
* below 1 µs of host time per guest instruction for passes 1–6 together;
* every table (decoders, builders, the fusion automaton, emission
  templates, costs) generated at build time;
* no search at run time. The run-time side only matches what the build
  proved.

## Lightening ctil and isel

Every ISA is written in the same primitives, so most pair-specific code is
the same algorithm spelt three times. It collapses into one generic
algorithm, parameterised by small tables:

| Today, per pair | Generic replacement |
|---|---|
| `ppu-result`, `rv64-guest-result`, `spu-lane-map`: what a guest instruction writes | one `guest-writes`: symexec under assumptions derived from the instruction (flag fields, register fields): `guest.lisp` |
| `ppu-guards`, `rv64-guards`, `mips-guards` (near copies) | one guard finder, `guest-guards` (done) |
| `x86-tile-variant` (`rv64-tile` and `mips-tile` are one now: `insn-tiles`; the SPIR-V pairs' two builders one: `spv-tile`): a host form as a tile | one catalogue builder: a host form *is* an instruction run symbolically; its operand kinds come from the host's operand table (register class, immediate width and extension, memory) |
| `verify-ppu`, `verify-rv64`, `verify-spu` (~60 lines each of random sampling) | `prove-writes` (verify.lisp, done for the PowerPC and RV64 pairs) with each host's operand view (`x86-operand-value`, `insn-operand-value`, `gpu-operand-value`: three lines each, in the host layers); sampling, one `verify-plans` for the CPU pairs (done), stays only as the secondary check for floats |
| `simp`, `strip-mod`, `bit-canon`, `uwidth`, `const-range`, `modular-width`: hand-written normalisers that must be right | e-graph classes steer the search; the prover checks the result, so a normaliser only has to be useful, not correct |
| `*bind-target*`, `vocabulary-alternatives` (core identities, x86's no more), `*leaf-cost*` hooks of `cover` | the operand model (what a register or an immediate holds) plus the e-graph's classes; soundness from the proof |
| per-pair emitter generation in `src/rec/gen.lisp` | base tokens + extension tokens, emission tables from each host's encodings |

After that, a pair is the following, and adding a pair is a page of
tables, not a front-end:
* the guest's field-assumption table;
* the host's operand model;
* the host catalogue filter (forms the CPU has, priced by the model);
* the register map.

ctil itself changes little. It gains primitives where interpretation is
too slow: `sat.c` today, perhaps e-graph hash-consing later. Its evaluator
was measured at about 1 µs per primitive operation (a loop of eight
operations ran 1 M iterations in 10.9 s), which is why the solver lives in C
and the bit-blaster, at one call per gate, stays in Lisp.

## Plan and measurements

Baselines (main 966f111 and the native branch 94f4458, i5-9400, `-O2`):

| Measure | Now |
|---|---|
| BLES02219, 300 flips, real fps | 42.8 (main); 49.4 (native branch) |
| native share of block instructions (BLES02219) | 40.9% (main); 47.3% (native) |
| `rec_bench` alu / sum / disc speed-up over the interpreter | x4.1 / x1.3 / x1.24 |
| integer coverings proved | 78 of 78 (sampled before) |

| Phase | Work | Goal (measured) |
|---|---|---|
| P0 (done) | SAT prover; every integer covering proved | 78/78 proved; under 2 s |
| P1 (started: "Where it stands") | e-graph + tiling over classes; CEGIS with SAT holes; rules for single instructions | today's coverings rediscovered at equal or lower cost; new coverings for the rotate/mask, shift, high-multiply, count-leading-zeros and halfword-load families; synthesis under 60 s per pair, cached |
| P2 | sequences: generic fusion candidates, rules proved | compare → branch, carry chains (`subfc`+`subfe` → `SUB`+`SBB`), `addis`+`addi` → one constant, load → op; count of proved sequence rules |
| P3 | RVSDG on straight-line blocks: dead-state elimination, CSE, folding, fusion | flag writes eliminated (share of CR0/XER writes dead); `rec_bench` alu ≥ x6, disc ≥ x2; < 1 µs per guest instruction |
| P4 | superblocks and traces, γ/θ regions, load-time discovery, persistent cache | BLES02219 fps; native dynamic share ≥ 90%; time to a translated executable |
| P5 | floats: derivation-based rules, then `fpsat`-style circuits | FPU/VMX rules proved, counted apart from sampled ones |

## Prior work

* The intermediate representation is the RVSDG of Reissmann et al.
  [RVSDG20].
* The search combines:
  * equality saturation [TATE09] in its e-graph form [EGG21];
  * counterexample-guided synthesis from sketches [SKETCH06] and from a
    component library [GJTV11];
  * stochastic superoptimisation [STOKE13];
  * a synthesising superoptimiser over SAT [SOUPER17], which is closest
    in spirit: integer rules proved by a solver, costed and cached.
* Learned, proved peephole rules for binary translation are [BA06].
* The proofs are CDCL [GRASP99] [CHAFF01] on Tseitin clauses [TSEITIN70]
  of an and-inverter graph.
* The techniques were taken from ucas [UCAS]:
  * `src/sat.c`: the AIG and the solver;
  * `src/nodesat.c`: bit-blasting expressions;
  * `src/cf_synth.c`: CEGIS with holes;
  * `src/stoch.c`: STOKE-style MCMC (the engine `src/isel/stokecore.lisp`,
    which `src/isel/stoke.lisp` uses);
  * `src/egraph.c`: saturation and extraction (the engine
    `src/isel/fegcore.lisp`, which `src/isel/feg.lisp` uses);
  * `src/fuse.c`: fusion covering (the engine `src/isel/fusecore.lisp`);
  * `src/fpsat.c`: float circuits;
  * `src/x86mca.c`: block costs;
  * `src/find.c`: the term bank of rule inference [RULER21], the snippet DB
    and the constant holes (the engine `src/isel/holecore.lisp`).

## Open problems

1. **Trust in symexec.** Proofs are about what symexec extracts. A
   symexec bug that changes both the guest and the host side the same way
   would not be caught. A second, independent extraction (lowering a body
   to the AIG directly, statement by statement) would close it.
2. **Certificates.** The solver's UNSAT answers are trusted. ucas's DRUP
   recording and checker (`sat.c`) can be ported to make every proof
   checkable by a small independent program.
3. **Floats.** Derivations are written by hand. A float circuit library
   (ucas's `fpsat.c`) would turn most into SAT proofs.
4. **Liveness across regions** needs the load-time analysis: without it, a
   flag at a region exit is live, and dead-state elimination stays inside
   blocks.
5. **Memory ordering.** The semantics do not model ordering (`lwarx`/
   `stwcx.`, `sync`). Rules that move loads and stores past each other need
   the state edges to carry it; the base set keeps one memory state edge
   until then.
