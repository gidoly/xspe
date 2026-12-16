<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/isa/crx` — National Semiconductor CompactRISC CRX

Standalone guest ISA description for the National Semiconductor CompactRISC **CRX** 32-bit little-endian embedded RISC architecture (`:isa.crx`, model `crx`), following [src/isa/sample](../sample/README.md).

## Architecture Summary

- **Registers (`state.lisp`)**: Sixteen 32-bit GPRs (`r0`–`r15`, with `r14` = `ra` return address and `r15` = `sp`), 16 banked user registers (`u0`–`u15`), 64-bit MAC accumulators (`hi:lo`, `uhi:ulo`), `psr` (`C`, `T`, `L`, `U`, `F`, `Z`, `N`, `E`, `P`, `I`), `intbase`, `isp`, `cfg`, `cpcfg`, `cen`.
- **Instruction Encodings (`alu.lisp`, `mem.lisp`, `flow.lisp`, `exec.lisp`)**: Variable-length 16/32/48-bit little-endian halfword stream normalized via `crx-fetch` (`(w0 << 16) | w1`), grounded in GNU binutils 2.44 (`include/opcode/crx.h`, `opcodes/crx-opc.c`, `opcodes/crx-dis.c`).
- **Condition Evaluation**: CompactRISC PSR evaluation (`crx-cond-p`) using dedicated `Z`, `L` (unsigned `>`), `N` (signed `>`), `C`, and `F` flags for `beq`–`bge`/`br`, `jcond`/`jump`, `scond`, `cmovcond`, and `cmpb<cc><b|w|d>`.
