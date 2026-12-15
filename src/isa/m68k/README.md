# src/isa/m68k: the Motorola 680x0 family

Package `ISA.M68K`. One description of the 680x0 family. Each CPU model is a
`defmodel` (`model/<name>.lisp`) and its own ISA on the one state (`m68k`),
as for MIPS. The build loads the models of `XSPE_M68K_MODELS` (all 15 by
default). A model's differences are `feature-case`, `model-case` and
`prop-case` forms, which ctil resolves when it transpiles. There is no
fork of the description for a model.

| Model | Level | Address bus | FPU | MMU | Frames |
|---|---|---|---|---|---|
| m68000, m68008, scc68070 | 0 | 24 (68008: 20) | - | - | 68000 |
| m68010 | 1 | 24 | - | - | 0, 8 |
| cpu32 | 1 | 24 | - | - | 0, 2, C |
| m68ec020, m68020 | 2 | 24, 32 | 68881 (68020) | 68851 (68020) | 0, 1, 2, 9, A, B |
| m68ec030, m68030 | 2 | 32 | 68882 (68030) | own (68030) | 0, 1, 2, 9, A, B |
| m68ec040, m68lc040, m68040 | 2 | 32 | 68040 subset | 68040 (not EC) | 0, 1, 2, 3, 4, 7 |
| m68ec060, m68lc060, m68060 | 2 | 32 | 68060 subset | 68060 (not EC) | 0, 2, 3, 4 |

## Files

| File | Contents |
|---|---|
| `package.lisp`, `model.lisp`, `model/*.lisp` | the package, the model properties and features, the models |
| `state.lisp` | the registers, the status register and stacks, exceptions, memory (big-endian, the address bus) |
| `defm68k.lisp`, `gen/opcodes.lisp` | the encodings (generated from binutils by `tools/isagen/m68k.lisp`), `defm68k` |
| `ea.lisp` | the 12 effective address modes, the brief and full extension words |
| `alu.lisp`, `move.lisp`, `shift.lisp`, `bits.lisp`, `bcd.lisp` | the integer instructions |
| `flow.lisp`, `sys.lisp` | program control, the system instructions |
| `fpu.lisp` | the FPU: the 68881/68882, the 68040's and 68060's subsets and their traps |
| `mmu.lisp` | the accesses of the models with an MMU |
| `exc.lisp` | exception processing, the frames of each model, RTE, interrupts, trace |
| `exec.lisp` | per model: executor, decoder, step, run; illegal and refused encodings |
| `asm.lisp` | an assembler at compile time (tests, programs) from the same encodings |
| `enc.lisp` | the run-time encoders (host role): `m68k-enc/NAME`, one per encoding name |
| `cost.lisp` | the prices of the host role: core's generic CPU model on each body |

## Use

```lisp
(let ((cpu (make-m68k)))
  (m68k-reset cpu #x1000 #x8000)   ; PC, supervisor SP
  (m68040-run cpu 1000))           ; up to 1000 steps of the 68040
```

The machine sets `m68k-irq` (the level) and `m68k-ivec` (the vector, or
`+ivec-autovector+`) for an interrupt. `m68k-stop` is 1 while STOP waits,
2 after a double bus fault, and 3 when the step meets a thing that is not
described yet. Then `m68k-refused` names it (`+refused-...+`, state.lisp).

## Not described yet (refused, named)

All 1309 instruction encodings across the 15 models have semantics. Remaining
runtime refusals (`m68k-refused`):

- The FPU (fpu.lisp): packed decimal, the transcendental operations
  (FSIN, FETOX ...), FMOVECR's undocumented offsets (`+refused-fpu+`); an
  enabled FP exception (`+refused-fp-trap+`); on the 68040 and 68060 an
  unsupported data type and an overflow or underflow
  (`+refused-fp-unsupp+`); FRESTORE of a busy frame (`+refused-fp-busy+`).
- Trace on change of flow (T0), and a fault while a frame is pushed (except
  the double bus fault, which halts).

Other gaps are named in the file headers: the caches and MMU ATCs are not
modelled (sys.lisp, mmu.lisp), an access that crosses a page is translated by
its first address (mmu.lisp), and the 68000 stacks an approximate PC for a bus
or address error (exc.lisp).

## As a host

The 680x0 is also a host (`-DXSPE_HOST=m68k`). The parts:

- Encoders: `enc.lisp` makes `m68k-enc/NAME` from the encodings of
  `gen/opcodes.lisp`; `m68k-emit16` writes a word big-endian.
- Tiles: `src/isel/m68k.lisp` takes each instruction's one write from its
  semantics (`symexec`). The condition codes that an instruction also
  writes are a clobber (`:clobbers (:ccr)`), not a second result.
- Prices: `cost.lisp` prices each body with core's generic CPU model
  (`generic-cpu`). There is no cycle-count model of a 680x0 yet (gap).
- The pair 680x0 -> 680x0: `src/isel/m68k.lisp` + generic solver (`src/isel/pair.lisp`), test `isel_m68k`.

A general operand is two fields, its mode `em` and its register `er`
(MOVE's destination `dm` and `dr`), declared as mode fields
(`defspecifiers` in `state.lisp`, `docs/norm.md`). An instruction with one
has a tile in its register modes (Dn, and An where its category allows
it), guarded by the mode.

Gaps: 82 instructions have a tile on the 68020 (EXT, SWAP, MOVEQ, the
register shifts and rotates, and the data register mode of MOVE, ADD,
SUB, AND, OR, EOR, NEG, NOT, CLR, ADDQ, SUBQ, MULU, MULS, BCHG, BCLR,
BSET, SF, ST and TAS). A memory mode has no symbolic result: it reads and writes
through `m-ea`. The guest's CCR result is not covered (the tiles drop the
CCR).

## As a guest of the recompiler

The 68000 on x86-64 (`src/isel/m68kx86.lisp`, `src/rec/m68kx86.lisp`, the
Mega Drive's `src/rec/md.lisp`): the plans of `*m68k-x86-groups*` cover the
CCR (the 16-bit SR) and are proved by SAT (`isel_m68kx86`). An instruction
with a general operand has plans in its register modes; in a memory mode
no guard holds (`rec-native-p`), so the block ends there and the
interpreter runs it with its extension words and bus cycles.
`rec_m68000_md` runs the same programs interpreted and recompiled.

## Regenerating gen/

Configure with `-DXSPE_REGEN=ON`, then build the target `m68k-regen`. The
test `m68k_regen` checks that the committed file is current.

## Tests

`tests/isa/m68k`: `m68k_sem` (results, condition codes, exceptions and frames
for each model), `m68k_enc` (decoder and encoders against GNU as),
`m68k_prog` and `lower_m68k_a` to `_d` (a program run by every model,
evaluated, and lowered to C by groups of models), `m68k_fpu` (the FPU per
model: results, FPSR, the conditionals, FSAVE frames, the 68040/060 traps),
`m68k_fpuprog` and `lower_m68k_fpu_m68020` to `_m68060` (an FPU program,
evaluated, and lowered once per model with an FPU), `m68k_mmu` (the
68040's and 68060's MMU), `m68k_regen`. `tests/isel`: `isel_m68k` (the host role).
