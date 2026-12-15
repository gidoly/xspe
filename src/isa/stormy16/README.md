# ISA.STORMY16 — Sanyo Xstormy16 16-bit RISC

Guest-only ISA model for the Sanyo Xstormy16 (model `xstormy16`).
Provides execution semantics and assembly parsing; no machine or host
pairing is defined.

## Specification Source

The canonical instruction-set description is the GNU Binutils CGEN
specification `cpu/xstormy16.cpu`, licensed under **GPL-3.0-or-later**.

## File Map

| File | Purpose |
|---|---|
| `model/xstormy16.lisp` | Top-level model definition (`defmodel xstormy16`) |
| `state.lisp` | Register file, PSW, and architectural state |
| `defst.lisp` | Instruction format and field definitions |
| `alu.lisp` | Arithmetic and logic operation semantics |
| `ldst.lisp` | Load and store semantics |
| `flow.lisp` | Branch, call, and return semantics |
| `exec.lisp` | Execution dispatch and trap handling |
| `asm.lisp` | Assembly parsing and encoding |

## Architectural Facts

- **Registers.** 16 general-purpose 16-bit registers (`r0`–`r15`).
  `r14` is hardwired as the Processor Status Word (PSW); `r15` is the
  stack pointer (SP).
- **Program counter.** 24-bit byte-addressed PC (`(unsigned-byte 32)`
  storage masked to 24 bits).
- **Endianness and encoding.** Little-endian. 16-bit and 32-bit
  instruction words are normalized as `(w0 << 16) | w1`, matching the
  CGEN directive `insn-lsb0? #f`.
- **Stack discipline.** The stack grows upward. `push` and `call`
  post-increment SP; `pop` and `ret` pre-decrement SP.
- **Word alignment.** Word-addressed operations clear bit 0 of the
  effective address.
- **PSW flags.** The PSW carries flag bits `z8` (bit 0, low-byte
  zero), `z16` (bit 1, 16-bit zero), `cy` (bit 2, carry/borrow), `hc`
  (bit 3, half-carry), `ov` (bit 4, signed overflow), `pt` (bit 5,
  even parity), `s` (bit 6, sign), and `Rpsw` (bits 15..12, active
  register index `Rx`).

## Tests

Instruction-level tests reside in `tests/isa/stormy16`.
