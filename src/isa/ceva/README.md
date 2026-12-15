# CEVA XpertTeak DSP (`src/isa/ceva/`)

Formalization of the CEVA XpertTeak DSP ISA (Teak / TeakLite-compatible 16-bit/32-bit DSP core) in both guest and host roles, cross-checked against `wwylele/teakra` (`decoder.h`, `interpreter.h`, `register.h`).

## Model
- `xpertteak` (`src/isa/ceva/model/xpertteak.lisp`): 16-bit little-endian instruction words (single-word 16-bit and expanded two-word 32-bit instructions), 18-bit word-addressed program memory (`prpage = 0`), 64K-word Harvard DMEM, four 40-bit accumulators (`a0`/`a1`/`b0`/`b1`), dual multiply-accumulate units (`p0`/`p1`), single-instruction `rep` and 4-level `bkrep` loops, and shadow banks (`banke`/`bankr`/`cntx`).

## Files
- `package.lisp`, `model/xpertteak.lisp`, `state.lisp`, `defceva.lisp`, `opcodes.lisp` (502 disjoint encoding patterns covering all 65,466 valid 16-bit words with 0 overlaps).
- `alu.lisp`, `mul.lisp`, `move.lisp`, `flow.lisp`, `exec.lisp`, `asm.lisp`, `enc.lisp`, `cost.lisp`.
- Host auto-recompiler integration: `src/isel/ceva.lisp` (`:ceva` host tiles auto-extracted from `DEFCEVA` semantics).
- Tests: `tests/isa/ceva/` (`ceva_sem`, `ceva_prog`, `lower_ceva`, `ceva_m68k`).
