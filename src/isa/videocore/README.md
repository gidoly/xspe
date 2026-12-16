<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/isa/videocore` — Broadcom VideoCore IV (VPU Scalar Core)

Guest ISA description for the Broadcom **VideoCore IV** 32-bit little-endian VPU scalar core (`:isa.videocore`, model `vc4`), grounded in the VideoCore IV Programmers Manual (`[VC4MAN]`).

## Architecture Summary

- **State & Flags (`state.lisp`)**: 32 scalar registers (`r0..r15` general, `r16..r24` extended with `gp=r24`, `sp=r25`, `lr=r26`, `tp=r29`, `sr=r30` (`U/I/S/CB/Z/N/C/V`), `pc=r31`), 32 processor control registers (`p0..p31`), and VideoCore IV inverted-borrow condition codes (`cs/lo` = `C=1` = unsigned `<`).
- **Variable-Length Scalar Instructions (`alu.lisp`, `exec.lisp`)**: 16-bit (`bkpt`/`nop`/`sleep`/`ei`/`di`/`rti`/`swi`/`b`/`bl`/`switch`/`version`/`ldm`/`stm`/`ld`/`st`/`b<cc>`/`010` reg-reg/`011` reg-imm), 32-bit (`addcmpb<cc>`, `b<cc>` 23-bit, `bl` 27-bit, indexed/pre-dec/post-inc/12-bit/16-bit `ld<w>`/`st<w>` including `ldsb`, 16-bit immediate ALU, conditional 3-op `op.cc`, IEEE 754 scalar FPU ops + `float6`, `ftrunc`/`floor`/`flts`/`fltu`, `mov p/r`), and 48-bit (`j`/`b`/`jl`/`bl`, 27-bit disp `ld<w>`/`st<w>`, 32-bit immediate ALU).
