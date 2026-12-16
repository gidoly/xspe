<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/isa/fr` — Fujitsu FR / F2MC-32 ISA (`FR60`)

Formalization of the Fujitsu FR / FR60 (`MB91460` series, manual `MN705-00001-3v0-E`) 32-bit big-endian RISC ISA following [src/isa/sample](../sample/README.md).

## Architecture
- **Model:** `fr60` (`src/isa/fr/model/fr60.lisp`) — 16-bit big-endian primary instruction words (`LDI:20` 32-bit, `LDI:32` 48-bit).
- **Registers:** `R0..R15` (`R13` virtual accumulator, `R14` FP, `R15` SP selected by `PS.S` between `SSP` and `USP`), `PC`, `PS` (`ILM` `[20:16]`, `SCR` `[10:8]`, `CCR` `[6:0]`), `TBR` (reset `#x000FFC00`), `RP`, `SSP`, `USP`, `MDH`, `MDL`.
- **Execution:** Delayed branches (`:D`) execute the 16-bit slot at `PC+2` (`CALL:D` saves `PC+4 -> RP`); `INT #u8` vectors through `TBR + 0x3FC - u8*4` saving `PS` and `PC+2` onto `SSP`.

## Files
- `files.cmake`, `package.lisp`, `model/fr60.lisp`, `state.lisp`, `alu.lisp`, `mem.lisp`, `flow.lisp`, `exec.lisp`, `asm.lisp`, `enc.lisp`, `cost.lisp`.
- Tests: `tests/isa/fr/` (`fr_sem`, `fr_prog`, `lower_fr`).
