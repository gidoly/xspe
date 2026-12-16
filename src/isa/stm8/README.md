<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/isa/stm8` — STMicroelectronics STM8

Standalone guest ISA description for the STMicroelectronics **STM8** 8-bit big-endian microcontroller core (`:isa.stm8`, model `stm8`) with 24-bit linear addressing, grounded in `[PM0044]` and `[STM8-BINUTILS]`.

## Architecture Summary

- **Registers (`state.lisp`)**: 8-bit accumulator `A`, 16-bit index registers `X` and `Y`, 16-bit stack pointer `SP`, 8-bit condition code register `CC` (`V`, `I1`, `H`, `I0`, `N`, `Z`, `C`), and 24-bit `PC`.
- **5-Page Instruction Set (`alu.lisp`, `exec.lisp`)**: Variable-length byte instructions across the base page and prefix pages `0x72`, `0x90`, `0x91`, `0x92` covering `A`/`X`/`Y`/`SP` addressing modes, `MUL`/`DIV`/`DIVW`, `RLWA`/`RRWA`, `BTJT`/`BTJF`/`BSET`/`BRES`/`BCPL`/`BCCM`, `MOV`/`EXG`/`EXGW`, `LDF`/`JPF`/`CALLF`/`RETF`, and stack/branch/interrupt control.
