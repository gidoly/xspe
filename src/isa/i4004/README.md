<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/i4004: Intel 4004 (MCS-4) 4-bit Microprocessor

Formal description of the Intel 4004 (`i4004`, 46 instructions, 8-bit opcodes
with 16-bit two-byte forms, 12-bit program counter, 3-level hardware return
stack, 4-bit accumulator, carry flag, 16 index registers `R0`–`R15` paired as
`P0`–`P7`, 8 RAM banks of 4002 main/status/output storage, and 4001 ROM ports),
derived from the Intel MCS-4 Assembly Language Programming Manual (Dec 1973).

Serves in both roles:
- **Guest** (`exec.lisp`, `asm.lisp`): decoder, executor, stepper (`i4004-step`,
  `i4004-run`, `i4004-reset`, `i4004-start`), and assembler.
- **Host** (`enc.lisp`, `cost.lisp`, `src/isel/i4004.lisp`): 8-bit encoder table,
  machine-cycle costs, and accumulator tiles derived symbolically from `ops.lisp`.
