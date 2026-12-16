# Transmeta Crusoe VLIW (`src/isa/crusoe`)

Package `ISA.CRUSOE`: 32-bit little-endian VLIW microcode architecture (`TM5900`, `TM5800`, `TM5400`) formalized from `[BF-INSIDE]`.

## Molecules and atoms

A bundle ("molecule") is 64 bits (types 1–3) or 128 bits (type 0), composed of 32-bit little-endian atoms:
- **Header (word 1 bits 31–29):** bits 30–29 select bundle type (`0`..`3`); bit 31 is the commit bit (`1` = commit working state into shadows and flush `#b` gated stores; `0` = keep speculative state).
- **Type 0 (128-bit):** `w0` = `BRU` (or 32-bit immediate when commit=0), `w1` = `ALU0`, `w2` = `ALU1`, `w3` = `LSU`.
- **Type 1 (64-bit):** `w0` = `ALU1`, `w1` = `LSU`.
- **Type 2 (64-bit):** `w0` = `ALU1` (or `imm32` when `ALU0` opcode matches `#x183`), `w1` = `ALU0`.
- **Type 3 (64-bit):** `w0` = `BRU`, `w1` = `ALU0`.

All slots in a molecule issue in parallel against pre-bundle register/flag snapshots (`r63` = `%zero`, `r62` = `%sink`, `r47` = SP).

## State, selectors, and verification status

- **Shadow register file & gated store buffer:** `#b` stores (`sel` bit 4 = `1`) wait in the store buffer until a committing bundle flushes them (`crusoe-commit`); traps/faults discard them and restore working GPRs and `sr0` from shadow copies (`crusoe-rollback`).
- **Special Registers:** 4 banks × 64 32-bit registers (`sr0` working EFLAGS, `sr1` architectural EFLAGS, `sr58` BRU link register).
- **Coverage:** Implements all 32 TM5900 hardware-verified `(opcode, slot)` operations plus core CMS 4.x image-inferred ALU/LSU/SR/BRU encodings (image-inferred entries marked `UNVERIFIED` in `defcrusoe` / `README.md`).

## Files

- `files.cmake`: `XSPE_CRUSOE_MODEL` (`tm5900` default, `tm5800`, `tm5400`) and file list.
- `package.lisp`, `model.lisp`, `model/{tm5900,tm5800,tm5400}.lisp`, `state.lisp`, `defcrusoe.lisp`: package, models, architectural/shadow state, store buffer, condition latch.
- `alu.lisp`, `mem.lisp`, `bru.lisp`, `exec.lisp`: ALU0/ALU1 + divstep + SR, LSU + `#b`/`#nb` store buffer, BRU, parallel molecule step/run loop.
- `enc.lisp`, `asm.lisp`: atom encoders, bundle packers, and memory emitters.
