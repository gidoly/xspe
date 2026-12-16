# CEVA XpertTeak DSP (`src/isa/ceva/`)

Formalization of the CEVA XpertTeak DSP ISA (Teak / TeakLite-compatible 16-bit/32-bit DSP core) in both guest and host roles, cross-checked against `wwylele/teakra` (`decoder.h`, `interpreter.h`, `register.h`).

## Models
- `xpertteak` (`src/isa/ceva/model/xpertteak.lisp`): 16-bit little-endian instruction words (single-word 16-bit and expanded two-word 32-bit instructions), 18-bit word-addressed program memory (`prpage = 0`), 64K-word Harvard DMEM, four 40-bit accumulators (`a0`/`a1`/`b0`/`b1`), dual multiply-accumulate units (`p0`/`p1`), single-instruction `rep` and 4-level `bkrep` loops, and shadow banks (`banke`/`bankr`/`cntx`).
- `cevax` (`src/isa/ceva/model/cevax.lisp`): CEVA-X DSP core used in the DJI Sparrow 2 (`djis2`), with 1-to-4-cell little-endian instructions under the 16-byte line-reversal mapping (`lmap`), `F8xx` 32-bit immediate and branch prefixes, sixteen 40-bit accumulators (`a0..a15`) with `modg` saturation control, `r0..r7`/`g0..g7`/predicate/loop (`lci0` + `SQ.bkrep`) units, CPM Program/Data DMA (`0x08..0x24`), and dual 64-byte (`16 x 32-bit`) vector units (`vi0..11`, `vo0..3`, `vc0..3`).

## Files
- Shared model switcher: `files.cmake` (`XSPE_CEVA_MODEL=xpertteak|cevax`).
- `xpertteak`: `package.lisp`, `model/xpertteak.lisp`, `state.lisp`, `defceva.lisp`, `opcodes.lisp`, `alu.lisp`, `mul.lisp`, `move.lisp`, `flow.lisp`, `exec.lisp`, `asm.lisp`, `enc.lisp`, `cost.lisp`.
- `cevax`: `model/cevax.lisp`, `cevax/{package,state,defcevax,alu,mem,flow,vec,exec,asm,enc,cost}.lisp`.
- Host auto-recompiler integration (`xpertteak`): `src/isel/ceva.lisp` (`:ceva` host tiles auto-extracted from `DEFCEVA` semantics).
- Tests: `tests/isa/ceva/` (`ceva_sem`, `ceva_prog`, `lower_ceva`, `ceva_m68k`, `cevax_sem`, `cevax_prog`, `lower_cevax`).
