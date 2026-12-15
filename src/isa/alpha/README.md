# src/isa/alpha: the DEC Alpha AXP family

Package `ISA.ALPHA`. One description of the Alpha CPUs. Each CPU model is
a `defmodel` (`model/<name>.lisp`) and its own ISA on the one state
(`alpha`), as for the SuperH and the 680x0. The build loads the models of
`XSPE_ALPHA_MODELS` (all by default). The encodings each model decodes
come from binutils' table (`gen/`, `tools/isagen/alpha.lisp`). AMASK, IMPLVER and
the lock range are model values.

| Model | Chip | IMPLVER | AMASK | Extensions |
|---|---|---|---|---|
| ev4 | 21064 | 0 | 0 | - |
| ev45 | 21064A | 0 | 0 | - |
| ev5 | 21164 | 1 | 0 | - |
| ev56 | 21164A | 1 | `#x1` | BWX |
| pca56 | 21164PC | 1 | `#x101` | BWX, MVI |
| ev6 | 21264 | 2 | `#x303` | BWX, FIX, MVI, precise traps |
| ev67 | 21264A | 2 | `#x1307` | BWX, FIX, CIX, MVI, precise traps |
| ev68 | 21264B/C | 2 | `#x1307` | as ev67 |

The AMASK and IMPLVER values, like every rule here, come from memory of
[AAH] and are *(unverified)*: the handbooks are not at hand
(docs/refs.md).

This description is of the CPU only: the instructions, the registers, the
traps as they are raised, and CALL_PAL. The PALcode and everything behind
it belong to the machine (see "The boundary").

## Files

| File | Contents |
|---|---|
| `package.lisp`, `model.lisp`, `model/*.lisp` | the package, the model properties, the models |
| `state.lisp` | R0-R31, F0-F31, PC (bit 0 = PAL mode), FPCR, IPR table (1024 slots), lock flag and locked address, cycle counter, exceptions and arithmetic trap summary, memory (little-endian, 64-bit) |
| `defalpha.lisp`, `gen/opcodes.lisp` | the encodings (generated from binutils by `tools/isagen/alpha.lisp`), `defalpha`, `defopr` (register and literal forms), `deffp` (a family of FP qualifiers) |
| `int.lisp` | integer operate, loads and stores, LDx_L/STx_C, branches, jumps, barriers, RPCC, AMASK, IMPLVER |
| `byte.lisp` | EXT/INS/MSK, ZAP/ZAPNOT, BWX's SEXTx, CIX's counts, MVI |
| `ieee.lisp` | IEEE S and T with every qualifier, FPCR, the sign copies, FCMOV, FBxx, the S register layout, FIX's square roots and moves |
| `vax.lisp` | VAX F, G and D: register and memory layouts, the arithmetic exactly on the core's extended format, the conversions |
| `pal.lisp` | CALL_PAL into the machine's PAL hook; PAL mode (`PC<0>`) and EV4/EV5/EV6 `HW_MFPR`, `HW_LD`, `HW_MTPR`, `HW_REI`/`HW_RET`, `HW_ST` opcodes (`0x19/1B/1D/1E/1F`), `alpha-ipr-read`/`alpha-ipr-write` hooks |
| `exec.lisp` | the guest role: executor, decoder, step, run (`define-alpha-cpu`) |
| `asm.lisp` | `alpha-assemble`: words from the same encodings, for tests |
| `lat.lisp` | the 21064/21164/21264 latencies and repeat rates: the cycle counter's count and the prices |
| `enc.lisp`, `cost.lisp` | the host role: `alpha-enc/NAME` encoders and `alpha-emit32`; the prices |

## Use

`(<model>-start cpu pc)` starts a program. `(<model>-step cpu)` runs one
instruction and `(<model>-run cpu n)` runs up to N, stopping when an
exception is pending (`alpha-exc`) or the CPU stops (`alpha-stop` 3:
refused, `alpha-refused` names why). A pending exception leaves pc at the
instruction that raised it, which is the run-loop contract of docs/isa.md.
The machine delivers it to its PALcode.

## Traps

Alpha arithmetic traps are imprecise. The model property
`:precise-traps` selects how they are reported, and ctil resolves it
when it transpiles, so the choice costs nothing at run time (state.lisp).

- **ev6, ev67, ev68:** a trap is reported at its own instruction, and
  the trap PC (`alpha-faddr`) is the next instruction.
- **ev4 to pca56:** a trap is held in its shadow. Further traps add to
  the exception summary (`alpha-exc-sum`: SWC INV DZE OVF UNF INE IOV)
  and the register write mask (`alpha-exc-mask`: bit n for Rn, bit 32+n
  for Fn). The held trap is taken at the next TRAPB, EXCB, CALL_PAL,
  branch or jump, before that instruction runs; the trap PC is that
  instruction.

An integer /V instruction writes its result, then traps. An FP trap
leaves the destination UNPREDICTABLE, written as `(undefined 64)`.

## As a host

- Encoders: `enc.lisp` makes `alpha-enc/NAME` from the encodings of
  `gen/opcodes.lisp`. `alpha-emit32` writes a word little-endian.
- Latencies: `lat.lisp` gives each instruction's latency and repeat rate
  on a model, by its class and the chip generation (IMPLVER), from the
  hardware reference manuals' tables *(unverified, from memory)*. The
  cycle counter adds each instruction's repeat rate.
- Prices: `alpha-insn-cost-units` gives 1000 per cycle of repeat rate
  plus the latency, from the same tables (not core's generic CPU model).

- Tiles: `src/isel/alpha.lisp` takes each instruction's one write from
  its semantics (`symexec`). The cycle counter's write, a store's
  clearing of the lock and an FP operation's FPCR bits fall away from it
  as clobbers (`:pcc`, `:lock`, `:fpcr`); the F registers are the
  matcher's second register class.
- Constants: a value of the instruction's fields alone (IMPLVER's, AMASK's
  of another model) is a leaf the translator loads from R31, priced as
  LDA, LDAH and LDA, or the five instructions of a 64-bit value
  (`alpha-leaf-p`, `alpha-leaf-cost`).
- The pair Alpha -> Alpha: `src/isel/alpha.lisp` + generic solver (`src/isel/pair.lisp`), test `isel_alpha`
  (EV67 on itself, EV4 and EV56 on EV67, EV5 on itself).

Gaps: a /V instruction on a model before EV6 holds its trap in the
shadow and is no tile. There is no Alpha recompiler back end (`src/rec`) and no
`XSPE_HOST=alpha` build.

## HLE and LLE

CALL_PAL raises `:call-pal` with `alpha-palfn` set.

- An HLE build moves pc past the CALL_PAL and calls `alpha-pal-hook`.
  This is the machine's HLE layer: its PALcode functions (callsys,
  rduniq, ...) on the state.
- An LLE build, or a run with no build model, leaves the exception
  pending for the machine's PALcode.

No operating system's PALcode is hard-wired. The default hook refuses
(`+refused-no-pal+`).

## The boundary

These belong to the machine:

- the PALcode
- the memory management behind the virtual address
- the interrupts
- the console firmware
- the processor's internal registers

No PALcode or SRM image is part of the repository.

## Not described yet (named)

- The cycle counter counts each instruction's repeat rate in order. It
  has no dual issue, stalls, cache misses or mispredicts.
- Literal forms of SEXTB/SEXTW, CTxx and the MVI ops: binutils' table has
  none.
