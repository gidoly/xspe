<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# SM86: NVIDIA Ampere shaders

The Switch 2's GPU runs SM86 shaders: 128-bit instruction words, one warp
of 32 lanes here. See [docs/a64-from-sail.md](../../../docs/a64-from-sail.md).
The integer, predicate, attribute, system value, memory, texture,
surface, float, FP64, FP16x2, warp-collective, control-flow and tensor-core
instructions have their semantics.

| File | Contents |
|---|---|
| `state.lisp` | `defisa sm86` (128-bit words), one warp: R0-R254 and RZ and P0-P6 and PT a lane, UR0-UR62 and URZ and UP0-UP6 a warp, constant buffers, shared and local memory; where the warp width is used |
| `defsm.lisp` | `defsm86enc` (a generated encoding), `defsm86` (semantics on it), and `defsm86-alu`: one body for each of an ALU instruction's forms and its uniform forms, its operands (`op-a`, `op-b`, `op-c`, their negations, `uni`) put in place for each form, a form that no source describes refused |
| `gen/enc.lisp` | 355 encodings: each opcode, and each ALU instruction's forms (`-rr -ri -rc -ir -cr -ur -ru`, the kinds of b and c), from ScarletNX's Sail and `sm86.decode` (`tools/sailscaf`, `tools/sailscaf/sm86.names`); a constant operand's bindless bit 91 is the field `cbuf-cx` |
| `gen/stubs.lisp` | not loaded: each form's Sail as a comment and a `(todo)` body |
| `int.lisp` | IADD3, IMAD (and .WIDE, .HI), IMNMX, SEL, FLO, POPC, BREV, IABS, SGXT, MOV, LEA, LOP3, SHF, PRMT, P2R, UP2UR, R2P, CS2R, R2UR and their uniform forms |
| `pred.lisp` | ISETP, PLOP3 and their uniform forms; PSETP refused |
| `io.lisp` | ALD, AST, IPA, IPA.U, S2R, S2UR, LDC, ULDC, ULDC.IDX; OUT, ISBERD and ISBEWR refused |
| `fpu.lisp` | FADD, FMUL, FFMA, FMNMX, FSET, FSETP, FSEL, MUFU, F2F, F2I, I2F, FRND |
| `fp64.lisp` | DADD, DMUL, DFMA, F2F64, F2I64, I2F64 (`UNVERIFIED` edge traps) |
| `fp16.lisp` | HADD2, HMUL2, HMNMX2, HFMA2, HSETP2, F2FP, I2FP, F2IP, FSWZADD (`UNVERIFIED` FTZ/edge rounding) |
| `ldst.lisp` | LDG, STG, LDS, STS, LDL, STL (and `-NOU`), ATOMG, RED, ATOMS, ATOMS.POPC.INC, MEMBAR, BAR |
| `tex.lisp` | TEX, TEX.B, TEX.U, TLD, TLD.U, TLD4, TLD4.B, TLD4.U, TXQ, TXQ.B, TXQ.U, TMML, TXD, TXD.U, SULD.P, SUST.P, SURED, SUATOM |
| `flow.lisp` | BRA, EXIT, KILL, NOP, DEPBAR, BSSY, BSYNC, BREAK, ERRBAR, WARPSYNC, LEPC, BMOV; STUB_SET and STUB_END refused |
| `warp.lisp` | SHFL, VOTE, UVOTE, MATCH, REDUX (`UNVERIFIED` inactive/lone lane rules) |
| `tensor.lisp` | HFMA2.MMA, MOVM, LDSM, HMMA (`UNVERIFIED` warp matrix fragments) |
| `exec.lisp` | the executor, the decoder, one warp's step with the guard predicate (a uniform one for the uniform datapath) |
| `asm.lisp` | `sm86-assemble` (a word from named fields, with NAK's words for the fields not given), `sm86-program` (labels), `sm86-disassemble` |
| `host.lisp` | SPIR-V host support: `*sm86-modifier-sets*`, bindless handle tracking (`sm86-track-handle`, `sm86-btag-*`) across `mov`/`umov`/`r2ur`/`ldc`/`uldc`/`lop3`/`iadd3`/`shf` and CFG predecessors, and 32-word SPH v4 interface mapping (`sm86-sph4-input`, `sm86-sph4-output`, `sm86-sph4-dual`, `sm86-sph4-iface`) |

Standalone 32-word SPH v4 stage mapping is in `host.lisp` (`sm86-sph4-*`); `src/isa/sm53` (`gen/sph.lisp`, `sph.lisp`: `mx-sph4-input`, `mx-sph4-output`) carries Maxwell's matching definitions when SM53 is loaded. The test `sm86_enc_nak` checks the fields' places against NAK's encoder (`XSPE_REGEN`), and `sm86_host` checks SPH v4 interfaces and bindless handle tracking.

HYPOTHESIS (no source fixes them; each file's header says more): LEA's
negated carry where the shifted value is 0 (the Sail's, NAK differs);
ALD's and AST's address Ra + ADDR (Maxwell's); R2UR's value where the lanes
differ (the last active lane's); `ldst.lisp` global/shared/local atomics
run sequentially per lane (`ATOMS.POPC.INC` reduces active lanes one by
one), shared/local out-of-bounds wrapping, and `MEMBAR` as a single-lane
no-op; `tex.lisp` DC sample `(result, 0.0, 0.0, 1.0)` layout and
`TXD`/`TMML`/`SULD.P`/`SUST.P`/`SURED`/`SUATOM` notinline stub hooks.

Sources ([SCARLETNX], [NAK], docs/refs.md): ScarletNX `src/nx/gpu/shader/sail/sm86.sail`, `sm86.decode` (its
encodings are Mesa NAK's, MIT, and CuAssembler's records), and the
operand decode of `sm86_decode.c`. The Sail describes ScarletNX's
translator, not the hardware.

## The normalized vocabulary

As SM53's: `defregs` (`gpr` and `ugpr` with RZ and URZ as zero
registers, `pr` and `upr` the predicates as one register each, PT and UPT
bit 7, always 1; `pred`, `set-pred`, `upred` and `set-upred` are SM86's own
macros over them), `defexceptions`, `defcontrol` (16-byte
instructions), `defmem` (little-endian). The candidates:

| Helper | Meaning |
|---|---|
| the slot macros `sm86-ur`, `sm86-up` | a register file that the warp shares, reached from a lane: `defregs` has no key for a file outside the state |
| `:uniform t` (core's `defregs`, docs/norm.md) | UGPR and UPR are the same in each lane: the generic front's `guest-uniform-value-p` tells a write that reads only them (the Switch 2 plan's H2, test isel_sm86uni) |
| core's `lut3` | LOP3's and PLOP3's truth tables, folded where the table is a constant (H7) |
