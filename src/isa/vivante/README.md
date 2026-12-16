<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/isa/vivante` — Vivante GCxxx Unified Shader ISA

Guest ISA description for the Vivante **GCxxx** (`gc2000`) 128-bit (`4 x 32-bit` little-endian) unified vertex/fragment/compute shader ISA, grounded in `ilbers/etna_viv` (`rnndb/isa.xml`, `doc/isa.md`) and upstream Mesa Etnaviv (`[ETNAVIV]`, `[MESA-ETNAVIV]`).

## Architecture Summary

- **State & Register Groups (`state.lisp`)**: 64 vec4 temporary registers (`t0..t63`), 256 vec4 uniform registers (`UNIFORM_0` `u0..u127`, `UNIFORM_1` `u128..u255`), internal registers (`i0..i3`), 4-lane integer address register (`a0.xyzw` via `MOVAR`/`MOVAF`/`MOVAI` and `INST_AMODE`), 16-entry call stack, and 16 condition predicates (`TRUE`/`GT`/`LT`/`GE`/`LE`/`EQ`/`NE`/`AND`/`OR`/`XOR`/`NOT`/`NZ`/`GEZ`/`GZ`/`LEZ`/`LZ`).
- **128-Bit Instruction Set (`exec.lisp`, `asm.lisp`)**: Split 7-bit opcode (`w0[5:0] | w2[16]<<6`), split 3-bit data type (`F32`, `S32`, `S8`, `U16`, `F16`, `S16`, `U32`, `U8`), per-source 8-bit swizzle + `NEG` + `ABS` + `AMODE` + `RGROUP`, destination write mask (`X/Y/Z/W`) and `SAT`, IEEE 754 float/vec4 ALU (`ADD`/`MAD`/`MUL`/`DST`/`DP2`/`DP3`/`DP4`/`MOV`/`RCP`/`RSQ`/`SELECT`/`SET`/`EXP`/`LOG`/`FRC`/`SQRT`/`SIN`/`COS`/`FLOOR`/`CEIL`/`SIGN`/`CMP`/`DIV`), integer/bitwise ops (`IMULLO0`/`IMULHI0`/`IMADLO0`/`IADDSAT`/`IDIV0`/`IABS`/`LEADZERO`/`LSHIFT`/`RSHIFT`/`ROTATE`/`BITSELECT`/`POPCOUNT`/`BIT_REV`/`BYTE_REV`), control (`CALL`/`RET`/`BRANCH`/`TEXKILL`), and memory/atomics (`LOAD`/`STORE`/`ATOM_*`).
