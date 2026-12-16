<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/isa/rogue` — Imagination PowerVR Rogue USC

Guest ISA description for Imagination Technologies **PowerVR Rogue** Unified Shading Cluster (`:isa.rogue`, model `rogue`), grounded in upstream Mesa `src/imagination/pco` (`pco_isa.py`, `pco_ops.py`, `pco_const_imms.c`, `pco_binary.c`, `[MESA-PCO]`).

## Architecture Summary

- **Register Banks (`state.lisp`)**: `F_REGBANK` banks `temp` (`r0..r255`), `vtxin` (`vi0..vi63`), `coeff`/`coeff_alt` (`cf0..cf63`), `shared` (`sh0..sh127`), `special` (`sc0..sc147` constants from `pco_const_imms.c`, `pixout`/`intern`/`global`), `idx0`/`idx1` indexed temporaries, predicate `p0`, execution predicate stack `pe`/`pe-stack`, and `link`.
- **Execution Groups (`exec.lisp`, `asm.lisp`)**: Main ALU (`FADD`, `FMUL`, `FMAD`, `MOVC`, `SNGL` (`RCP`, `RSQ`, `LOG`, `EXP`, `BYP`, `SINC`, `ARCTANC`), `ADD6432`/`ADD64`/`MADD32`/`MADD64`, `TST` over `F32/U16/S16/U8/S8/U32/S32`), Bitwise (`BYP` imm32, `CBS`/`FTB` count + `REV`/`LSL` shift1 + `OR/AND/XOR/NOR/NAND/XNOR` + `LSL/SHR/ROL/ASR` shift2), Backend (`UVSW`, `DMA LD/ST/ATOMIC`), and Control (`B`, `LAPC`, `CND.ST/EF/END`, `WDF`, `NOP.END`).
