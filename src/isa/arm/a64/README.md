<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# A64: AArch64 at EL0, and the privileged Cortex-A57

A Switch program runs A64 code at EL0 on a Cortex-A57 (the el0 model), a
Switch 2 program on a Cortex-A78C (the a78c model); the Switch's
Cortex-A57s run its firmware at EL3 and its kernel at EL1 (the a57 model,
below). The description is made as
[docs/a64-from-sail.md](../../../../docs/a64-from-sail.md) says: the encodings
come from the decode clauses of ScarletNX's `a64.sail` ([SCARLETNX] in
docs/refs.md: sail-arm's Armv9.4-A model, [SAILARM], BSD-3-Clause-Clear,
with ScarletNX's `nx.sail` fixups for EL0), and
the semantics are written by hand in the normalized vocabulary
(docs/norm.md) from the stubs.

| File | Contents |
|---|---|
| `model/el0.lisp` | the default model, a Switch program: EL0 only, SVC raises `:syscall` for the HLE system; the Cortex-A57's instructions (ARMv8.0, crypto, CRC32), no feature after ARMv8.0 |
| `model/a78c.lisp` | a Switch 2 program (src/sys/ounce): as el0, with the Cortex-A78C's features after ARMv8.0 ([SCARLETNX]'s a64.profile, target `ounce`): `:lor`, `:rcpc`, `:rcpc2`, `:lse`, `:rdm`, `:dotprod`, `:fp16`, `:flagm`, `:ras`, `:pauth`, `:pauth2`, `:qarma5` (ISAR1 #x01200031: APA 3, GPA 1); `:va-bits` 39 for XPAC and the code's bits |
| `model/a57.lisp` | the Cortex-A57 (r1p1): features `:el2 :el3 :mmu`; MIDR, CTR, DCZID, CLIDR, CCSIDR, the AArch64 and AArch32 ID registers, the PA size, the SCTLR resets |
| `sreg.lisp` | `*a57-sysregs*`: every system register of the a57 model, its encoding, access rule, kind and reset; `when-a64-has`; the slot indices `+sr-...+` |
| `state.lisp` | `defisa a64`; `defregs` (`gpr`, 32 registers of 64 bits, 31 the SP; `nzcv`, a flags register; `vreg`, V0-V31 of 128 bits; `fpcr` with AHP, DN, FZ, RMode; `fpsr` with QC and the cumulative flags; `tpidr` and `tpidrro`, 64-bit EL0 thread-ID registers), `defexceptions`, `defcontrol`, `defmem` (little-endian); register 31 as ZR or SP (`xreg`, `xreg-sp`, `set-x`, `set-x-sp`); the flags of a sum and of a logical result |
| `el.lisp` | a57: PSTATE, the banked SPs, exception entry (`a64-take`), the routing of synchronous exceptions, IRQ, FIQ, SError and the virtual ones, ERET and the illegal return, WFI and WFE, the timers' outputs, the reset |
| `bus.lisp` | a57: `a64-bus-read8` .. `a64-bus-write64` (PA, NS) and `a64-excl-global`, notinline: the machine's |
| `mmu.lisp` | a57: stage 1 translation of the 4 KiB granule (EL1&0, EL2, EL3), the TLB, the data accesses of the bodies (`a64-va-read8` ..), the fetch, AT, DC ZVA |
| `defa.lisp` | `defa64enc` (a generated encoding), `defa64`, `defa64w` (the 32-bit and 64-bit encodings of one body) |
| `gen/enc.lisp` | 962 encodings, one for each root decode clause of ScarletNX's `a64.roots` and of `tools/sailscaf/a64.roots` (B and BL; ERET, HVC, SMC, MSR (immediate), SYSL for the a57 model; UDF, and every ARMv8.0 FP, Advanced SIMD, crypto and CRC32 clause; SQRDMLAH, SQRDMLSH, SDOT, UDOT and FEAT_FP16's AdvSIMD forms for the a78c model; GMI, ADDG, SUBG and IRG for FEAT_MTE and USDOT/SUDOT for FEAT_I8MM and EOR3, SQADD, SQSUB, UQADD and UQSUB for FEAT_SVE2, the predicated ADD, SUB, AND, ORR, EOR, BIC, ABS, NEG, SABD, UABD, SMAX, SMIN, UMAX, UMIN and MUL for FEAT_SVE and SABA/UABA for FEAT_SVE2, from sail-arm's Armv9.4-A model), two where `sf` is free (`-32`, `-64`), from `tools/sailscaf --a64`. A second decode function of one name gets a suffix: the scalar (sisd) form keeps the plain name (`add-advsimd`), the vector form is `-single-simd`, `-int-simd` ..., and the FEAT_FP16 forms keep `-fp16` |
| `gen/stubs.lisp` | not loaded: each encoding's decode and execute functions as comments, the Sail primitives they reach with their norm forms, and a `(todo)` body |
| `int.lisp` | ADD, ADDS, SUB, SUBS (immediate, shifted register, extended register), ADC, ADCS, SBC, SBCS, AND, ANDS, ORR, EOR (immediate), AND, ANDS, ORR, EOR, EON, BIC, BICS, ORN (shifted register), LSLV, LSRV, ASRV, RORV, CLS, CLZ, RBIT, REV, REV16, REV32, UDF |
| `move.lisp` | MOVZ, MOVN, MOVK; SBFM, BFM, UBFM (LSL, LSR, ASR, SBFX, UBFX, BFI, BFXIL, SXTB, UXTH ... are these); EXTR (ROR immediate) |
| `cond.lisp` | CSEL, CSINC, CSINV, CSNEG (CSET, CSETM, CINC, CNEG ... are these); CCMP, CCMN (register, immediate); ConditionHolds; CFINV, RMIF, SETF8, SETF16 (FEAT_FlagM, `:flagm`) |
| `mul.lisp` | MADD, MSUB (MUL, MNEG), SMADDL, UMADDL, SMSUBL, UMSUBL, SMULH, UMULH (the core's `mulh`), SDIV, UDIV (a divisor of 0 gives 0, INT_MIN / -1 gives INT_MIN) |
| `branch.lisp` | B, BL, BR, BLR, RET, B.cond, CBZ, CBNZ, TBZ, TBNZ (`branch-to`, `pc-rel`, `link-address`), ADR, ADRP |
| `ldst.lisp` | the integer loads and stores in every addressing form (LDR, STR, LDRB, LDRH, LDRSB, LDRSH, LDRSW: post-indexed, pre-indexed, unsigned offset, unscaled LDUR/STUR, unprivileged LDTR/STTR, register offset; literal), the pairs (LDP, STP, LDPSW, LDNP, STNP), the prefetches (PRFM, PRFUM: nothing), the exclusives (LDXR, LDAXR, STXR, STLXR of each size, LDXP, LDAXP, STXP, STLXP, CLREX) on a value-based monitor, the ordered accesses (LDAR, STLR, LDLAR, STLLR, LDAPR, LDAPUR, STLUR, LDAPURS*), SVC, BRK and HLT. A field the decode clause fixes in part is fixed by `defa64x`, one instruction for each value |
| `lse.lisp` | the atomics of FEAT_LSE (model feature `:lse`): LDADD, LDCLR, LDEOR, LDSET, LDSMAX, LDSMIN, LDUMAX, LDUMIN, SWP (and ST<op>, Rt XZR), CAS, CASP, of each size and each order (A, L, AL: one body each, sequentially consistent as nx.sail's MemAtomic is), on core's `rmw-mem`: with the `a64-cas` switch a host atomic in the stripe of its line, else the plain read and write. An odd Rs or Rt of CASP is undefined |
| `pauth.lisp` | pointer authentication (FEAT_PAuth, `:pauth`). With no keys from the system, as ScarletNX runs it (HYPOTHESIS, Q4 (a) of the Switch 2's plan): PACIA .. PACDZB and AUTIA .. AUTDZB leave the pointer as it is, PACGA is ScarletNX's fixed mix. In mle and hle the HLE system can give the keys and SCTLR_EL1's EnIA .. EnDB (XSPE_A64_PAC_KEYS, XSPE_A64_PAC_ENABLE; the build model's `:a64-pac-keys`, `:a64-pac-enable`): constants that the macros fold. Then the code is ComputePAC with QARMA5, and AddPAC and Auth are FEAT_PAuth2's (`:pauth2`, `:qarma5`); the PAuth hints sign and authenticate too. In lle the guest's EL1 writes the keys with MSR: not described yet, refused. XPACI, XPACD, XPACLRI strip (bits 63 .. 39 from bit 55); BRAA .. BLRABZ, RETAA, RETAB branch to the authenticated pointer, LDRAA, LDRAB load at it; PAC-ADD and PAC-AUTH hold the choice of the keys |
| `sys.lisp` | MRS and MSR of the EL0 system registers (NZCV, FPCR, FPSR, TPIDR_EL0, TPIDRRO_EL0 read only, CTR_EL0, DCZID_EL0, CNTFRQ_EL0, CNTVCT_EL0 and CNTPCT_EL0 from `host-a64-counter`), SYS (DC ZVA; IC IVAU drops cached recompiled blocks of the line through `code-line-gone`; DC CVAC, CVAU, CVAP, CIVAC do nothing), HINT (NOP, YIELD..., and the PAuth hints, NOPs with the keys disabled, PAC-HINT with a key enabled), ESB (FEAT_RAS, `:ras`: nothing at EL0), DMB, DSB, ISB (what each orders for the other threads, `src/core/order.lisp`; nothing where the guest's threads never run at once); any other register or SYS is undefined at EL0 |
| `fp.lisp` | the FP rules around the core's IEEE primitives, from [SAILARM]'s `v8_base.sail`: FPCR's modes (RMode, FZ with IDC and UFC, FZ16 for f16 without IDC, DN, AHP), NaN processing and order, tininess before rounding, FPSR's flags (an hle build sets none but FRINTX's Inexact); FPMulAdd, FPMulX, FPCompare, FPRoundInt, FPMax/Min(Num), FPRecpX, FPToFixed, FixedToFP, FPConvert (single, double, half; round to odd), the reciprocal and square root estimates and steps, URECPE and URSQRTE |
| `fpu.lisp` | the scalar FP: FMOV (register, immediate, general), FABS, FNEG, FSQRT, FADD, FSUB, FMUL, FNMUL, FDIV, FMAX, FMIN, FMAXNM, FMINNM, FMADD, FMSUB, FNMADD, FNMSUB, FCMP, FCMPE, FCCMP, FCCMPE, FCSEL, FCVT, FRINTN/A/P/M/Z/X/I, FCVT{N,A,P,M,Z}{S,U}, SCVTF, UCVTF (integer and fixed point) |
| `vldst.lisp` | the loads and stores of V registers: LDR, STR (B, H, S, D, Q in every addressing form), LDP, STP, LDNP, STNP, LDR (literal), LD1-LD4 and ST1-ST4 (multiple and single structures, post-indexed), LD1R-LD4R |
| `simd.lisp` | the Advanced SIMD vocabulary: `vsized`, `ssized`, `fsized` (one body per element size), `a64-vmap` (a vector map of the arrangement's own elements, one `vlanes-le` that instruction selection reads as a lane map), `smap` (the scalar forms), `velems`, `part`, `set-narrow`, `satq` (with FPSR.QC), and the modified immediates' body (AdvSIMDExpandImm), which the shifts by immediate run for immh 0000 |
| `vint.lisp` | three same (ADD, SUB, the halving adds, SQADD ... the compares, MAX, MIN, ABD, ABA, MLA, MLS, MUL, PMUL, SQDMULH, SQRDMULH, SQRDMLAH and SQRDMLSH (FEAT_RDM, `:rdm`), SDOT and UDOT (FEAT_DotProd, `:dotprod`), the logic, BSL, BIT, BIF), pairwise (ADDP, SMAXP ...), across lanes (ADDV, SADDLV, SMAXV ...), two-register misc (ABS, NEG, SQABS, SQNEG, SUQADD, USQADD, CLS, CLZ, CNT, NOT, RBIT, REV16/32/64, SADDLP, SADALP ..., URECPE, URSQRTE, the compares against zero) |
| `vlong.lisp` | three different (SADDL ... SSUBW, ADDHN, RADDHN, SUBHN, RSUBHN, SABAL, SABDL, SMLAL, SMLSL, SMULL and the unsigned, SQDMULL, SQDMLAL, SQDMLSL, PMULL of 8 and 64 bits), by element (MUL, MLA, MLS, SMULL ..., SQDMULL ..., SQDMULH, SQRDMULH, SQRDMLAH, SQRDMLSH, SDOT, UDOT) |
| `vshift.lisp` | the shifts by immediate (SSHR ... URSRA, SHL, SLI, SRI, SQSHL, UQSHL, SQSHLU, SHRN ... SQRSHRUN, SSHLL, USHLL, SHLL, XTN, SQXTN, UQXTN, SQXTUN) and by register (SSHL ... UQRSHL) |
| `vperm.lisp` | DUP, INS, SMOV, UMOV, ZIP1/2, UZP1/2, TRN1/2, EXT, TBL, TBX, MOVI, MVNI, ORR, BIC (immediate), FMOV (vector, immediate) |
| `vfp.lisp` | the vector and scalar Advanced SIMD FP: three same (FADD ... FMLA, FMLS, FMULX, FABD, FRECPS, FRSQRTS, the compares), the compares against zero, FABS, FNEG, FSQRT, FRINT*, FRECPE, FRSQRTE, FRECPX, the conversions (FCVT* to integers, SCVTF, UCVTF, the fixed-point forms, FCVTL, FCVTN, FCVTXN), pairwise, across lanes (FMAXV ...), by element (FMUL, FMULX, FMLA, FMLS) |
| `crypto.lisp` | CRC32B/H/W/X, CRC32CB/H/W/X; AESE, AESD, AESMC, AESIMC; SHA1C, SHA1P, SHA1M, SHA1H, SHA1SU0, SHA1SU1, SHA256H, SHA256H2, SHA256SU0, SHA256SU1 (the rules and tables of src/isa/a32/crypto.lisp, kept apart so that a32 does not change) |
| `sys.lisp` (a57) | MRS, MSR of every register of `*a57-sysregs*` by its access rule (UNDEFINED, or the trap EC #x18 to the EL that controls it), MSR (immediate), SYS (TLBI, AT, DC, IC), WFI, WFE, SEV, SEVL, ERET, HVC, SMC; `fp-access-check` (CPACR, CPTR) for the FP and SIMD bodies |
| `exec.lisp` | the executor, the decoder, the step and the run loop |

Tests (`tests/isa/a64`): `a64_sys` runs the system instructions,
`a64_ldst` runs the loads, stores and
exclusives the same way, on memory it fills first. `a64_sem` runs words that `llvm-mc` encoded (an
encoder independent of the Sail) on values worked out from the Arm ARM's
rules, with the edge cases of each group (shifts by 0 and by the width
minus 1, INT_MIN / -1 and division by 0, NZCV after each conditional
compare, branch offsets at their limits), and the undefined encodings;
`a64_vsem` does the same for the SIMD, FP, crypto, CRC32 and the other
integer instructions (saturation and QC, shifts past the element,
FRECPE, FCVTXN's round to odd, FMAXNM's NaN, the CRC check values,
FIPS-197's first AES round);
`a64_prog` and `lower_a64` run a program with a loop, a call and a
return, evaluated and lowered to C, with the same output, and
`a64_vprog` and `lower_a64v` a program of every SIMD and FP group.
`a64_fpfix` and `lower_a64fpfix` (`fpfix.lisp`) run FRINTX with its
Inexact (each rounding mode, values already integral, NaNs, a subnormal
under FZ) and the conversions to and from fixed point with as many
fraction bits as the integer has (FCVTZS, FCVTZU, SCVTF, UCVTF with 64,
and 32 in the 32-bit forms: to a general register, Advanced SIMD scalar
and vector; in range, saturated, negative for the unsigned, NaNs),
evaluated and lowered; `a64_fpfix_hle` and `lower_a64fpfix_hle` run them
in an hle build (`hlebuild.lisp`), where the values are the same and
FPSR's cumulative flags stay clear, but FRINTX's Inexact. `a64_qemu`
(`qemu/`) is the independent check: one routine of every group run in
qemu-aarch64 -cpu cortex-a57 and in the interpreter, x0-x28 compared.
`a64_qemu_simd` (`qemu/simd.s`: the scalar FP under five FPCR settings,
NaNs of both kinds in both orders, infinities, zeros, subnormals, the
extremes, ties; 9474 records) and `a64_qemu_vec` (`qemu/vec.s`, made by a
generator outside the tree: every Advanced SIMD group at every
arrangement, the loads and stores of structures, the vector FP under the
five FPCR settings, the crypto, CRC32 and the other integer
instructions; 16107 records) compare a record of V0 or x0, FPSR and NZCV
after each instruction. They are skipped where qemu-aarch64 is missing.

The atomics (`lse.lisp`): `a64_sem` has a case of each instruction, size
and edge (the signed and unsigned order, a compare that fails, CASP with
XZR and with an odd Rs), and `a64_sem_cas` runs it again as host atomics
(the `a64-cas` switch) with the same output. `a64_lseprog` is a program
of them, evaluated, lowered with the plain read and write
(`lower_a64lse`) and with the unix resolute's host atomics
(`lower_a64lse_cas`). `a64_lse_kernel` and `a64_lse_host`
(tests/os/horizon, `lse.s`) run four guest threads of them on Horizon's
kernel, in the deterministic mode and on host threads: a count that an
atomic loses comes out short. `a64_qemu_a78c` runs `qemu/body.s`,
`qemu/lse.s` and `qemu/a78c.s` (RDM, DotProd, FlagM) on the a78c model and
in qemu-aarch64 -cpu neoverse-v1, a CPU with those features (qemu has no
Cortex-A78C; PAuth is left out, as Linux runs a program with its keys
enabled).

The A78C's other features: `a64_sem` has FlagM's and PAuth's cases
(the keys disabled: a pointer signed, authenticated and branched to as it
is; XPAC's strip at bit 55; PACGA's mix against ScarletNX's AddPACGA
worked out apart), `a64_vsem` RDM's and DotProd's (the saturation and QC,
the rounding of a negative sum, the 64-bit and scalar forms, each by
element, the sizes that are undefined). Both run on the a78c model.
PAuth with keys (`pacsem.lisp`, `pacprog.lisp`, on the build models
`pckeys.lisp` in hle and `pckmle.lisp` in mle): ComputePAC against
[QARMA]'s test vector, PAC then AUT round trips for each key and the hints,
a wrong modifier or key giving a pointer that is not canonical, a disabled
key keeping the pointer, PACGA under APGAKey. `lower_a64pac_hle` and
`lower_a64pac_mle` lower the program, and `a64_pacfold_hle` and
`a64_pacfold_mle` (`pacfold.cmake`) check that the C reads no key and no
enable bit at run time.
`a64_undef_a78c` and `a64_undef_el0` (`undef.lisp`) run the same words in
the two EL0 models: each A78C feature runs in a78c and is undefined in el0
(its hints NOPs: XPACLRI strips X30 only in a78c); the features the A78C
has not (JSCVT, FCMA, BF16, I8MM, SHA512, SHA3, SM3, FlagM2, FRINTTS, MSR
and MRS SSBS, DIT) and MSR PAN and UAO at EL0 are undefined in both.

## Feature gating and coverage

All 962 encodings in `gen/enc.lisp` have explicit `defa64` / `defa64x` /
`defa64w` semantics (100%). Encodings of features neither the Cortex-A57
([A57TRM]) nor the Cortex-A78C implements are gated by their model features
(`:hbc` for `BC.cond`, `:bf16` for `BFCVT`, `:jscvt` for `FJCVTZS`,
`:frintts` for `FRINT32X/Z` and `FRINT64X/Z`, `:bti`/`:chk`/`:clrbhb`/
`:csdb`/`:dgh`/`:gcs` for the system hints, `:mte` for `GMI`, `ADDG`,
`SUBG` and `IRG`, and `:i8mm` for `USDOT` and `SUDOT`, `:sve2` for `EOR3`, `SQADD`, `SQSUB`, `UQADD`, `UQSUB`, `SABA` and `UABA`, and `:sve` for the predicated `ADD`, `SUB`, `AND`, `ORR`, `EOR`, `BIC`, `ABS`, `NEG`, `SABD`, `UABD`, `SMAX`, `SMIN`, `UMAX`, `UMIN` and `MUL`), so they
remain undefined (or hint-space NOPs) on `el0`, `a57` and `a78c`, while
`a64_g4` and `a64_mte` exercise the new extensions. The MTE forms are from sail-arm's Armv9.4-A
model and the Arm ARM's shared pseudocode. The EL1 tag state that EL0 cannot
see (`GCR_EL1.Exclude`/`RRND`, PSTATE.TCO, the access enables) is the HLE OS's
and is a model fact (`g4`: access on, no excluded tags, `RRND` on, so
`RGSR_EL1` is never read); `RandomTag` is the generic counter's low four bits
(`mte.lisp`). SVE's Z registers are the V file at the described 128-bit vector
length, its predicate registers P0-P15 and FFR are declared only in a model
with SVE (`defregs`' `:when`, state.lisp), and a model with another length is
refused by name (`sve.lisp`). The A78C's features after ARMv8.0 (LSE, the ordered accesses, RDM,
DotProd, FP16, FlagM, ESB, PAuth) are the a78c model's: in `el0` and `a57`
they stay undefined too, their hints NOPs. The roots leave out vector BF16,
FCMLA, FCADD, FMLAL, USDOT, SUDOT, SHA512, SHA3, SM3 and SM4
(`tools/sailscaf/a64.roots` names them).

## Models

`XSPE_A64_MODEL` (src/isa/a64/files.cmake) is `el0` (the default),
`a78c`, `a57` or `g4` (the Pixel 9's Tensor G4: its measured HWCAP
features, SVE2 at a 128-bit vector length, i8mm, BF16 and MTE; the
features with no instruction description yet are facts for a later
one, and SVE is used only where predication pays, since 128 bits is
not faster than NEON); the nx machine's lle mode selects `a57`
(src/sys/nx/machine.cmake), the ounce machine `a78c`
(src/sys/ounce/machine.cmake). The choice is made when the description is
built (`feature-case`, `when-a64-has`, an instruction's `:feature`): the
el0 and a78c models have none of the a57 model's slots, bodies or tests,
and el0 has none of a78c's instructions. A test names the model it is
written for (`XSPE_A64_EL0`, `XSPE_A64_A78C`, `XSPE_A64_A57`,
tests/CMakeLists.txt): one with an instruction after ARMv8.0 runs on
a78c.

The a57 model is a Cortex-A57 at EL0 to EL3, all AArch64, after
[SAILARM]'s `v8_base.sail` (ARMv8.0: no PAN, no LSE, no hardware Access
flag, no RAS). Each core is an `a64` structure; the machine makes four,
steps them in turn and sets their inputs:

| Name | For the machine |
|---|---|
| `a64-mpidr`, `a64-rvbar` | set before `a64-reset`: MPIDR_EL1 (#x80000000 + Aff0 0-3 on the Switch), RVBAR_EL3 |
| `a64-reset` | the cold reset: EL3h, D A I F, the pc at RVBAR_EL3, the registers' reset values |
| `a64-step`, `a64-run` | one step (an interrupt taken, or an instruction; nothing while waiting), steps to a pc |
| `a64-irq`, `a64-fiq`, `a64-serror`, `a64-virq`, `a64-vfiq` | the inputs, levels (1 asserted), routed by SCR_EL3 and HCR_EL2 |
| `a64-wait`, `a64-event` | 1 in WFI, 2 in WFE (a step does nothing until an interrupt pends, or for WFE the event register); the event register, which another core's SEV sets |
| `a64-send-event` | notinline: SEV's message to the other cores (nothing by default) |
| `a64-tlb-flush-others` | notinline: a TLBI that reaches the Inner Shareable domain (the `...IS` forms; `HCR_EL2.FB`): the machine empties the other cores' TLBs with `a64-tlb-flush` (nothing by default) |
| `a64-counter` | notinline: the system counter (CNTPCT_EL0), the machine's (Horizon's kernel: the virtual clock's) |
| `a64-timer-lines` | the timers' outputs: bit 0 CNTPS (PPI 29), 1 CNTP (30), 2 CNTV (27), 3 CNTHP (26) |
| `a64-bus-read8`..`64` (pa ns), `a64-bus-write8`..`64` (pa ns v) | notinline: every physical access, fetches and table walks too, with its NS attribute (0 Secure) |
| `a64-bus-fetch-direct-p` (pa-page ns) | notinline: 1 for a page whose instruction words may be read from wide memory without the bus (0 by default). A core keeps the answer with its last page's translation: `a64-fetch-flush-all` when what it rests on changes |
| `a64-bus-data-direct-p` (pa-page ns write-p) | notinline: the same for data, aligned accesses of 1 to 8 bytes (0 by default), kept until `a64-data-flush-all`. While another core holds an exclusive monitor (`*a64-excl-mask*`) a store takes the bus, so a machine that sets or clears a core's monitor uses `a64-excl-set` and `a64-excl-clear` |
| `a64-excl-global` (cpu pa ns size store) | notinline: the global exclusive monitor; 1 (pass) by default |
| `a64-exc`, `a64-refused` | after a step: 0, or `+exc-refused+` and what was refused |

The a57 model refuses, by name (`a64-refused`), what it does not
describe: AArch32 at any EL (`+refused-aarch32+`), the 16 KiB and 64 KiB
granules (`+refused-granule+`), stage 2 translation
(`+refused-stage2+`), big-endian data (`+refused-bigend+`). Not there:
the debug exceptions (breakpoints, watchpoints, single step: their
registers are state only), the PMU's counting (its registers are state),
the caches (maintenance by VA translates and faults, nothing more).

Tests of the a57 model: `a64_a57` (the inputs, WFI and WFE, the timers,
the TLB, the exclusives, the refusals, four cores), `a64_a57prog` and
`lower_a57` (reset to EL0 and back through the MMU, evaluated and lowered
to C), and `a64_qsys` (`qsys/`): `prog.s` from reset through EL3, EL1 and
EL0, the MMU's faults, AT, DC ZVA and TLBI, in qemu-system-aarch64 -M
virt,secure=on,virtualization=on -cpu cortex-a57 and in the interpreter,
70 words compared.

## Candidates: helpers and primitives with no core form

The ISA's own helpers in `int.lisp`: `shift-reg` (ShiftReg), `extend-reg`
(ExtendReg), `bit-mask`, `logic-imm` and `logic-imm-undefined` (DecodeBitMasks),
`movewide`, `bitfield`, `extr-body`, and
these, which another ISA can use:

| Helper | Meaning |
|---|---|
| `replicate` | a field of WIDTH bits repeated through W bits (the Sail's Replicate) |
| `xreg`, `set-x` | register 31 as a zero register in some operand places only: `reg0` tests register 0 |
| `bit-mask`'s rotation | `rotr` of a width known only at run time (DecodeBitMasks' element) |
| EXTR's two words | ctil does not lower a shift of a 128-bit value by a run-time amount, so EXTR joins the two words' parts instead of shifting Rn:Rm (a ctil gap, not a missing form) |

The Sail primitives that the stubs reach and that the core cannot
express yet:

| Sail primitives | What is missing |
|---|---|
| `GuestLoadExclusive`, `GuestStoreExclusive`, `GuestExclusiveValue`, `GuestExclusiveStatus`, `ClearExclusiveLocal` | an atomic compare-and-swap for the monitor (ldst.lisp keeps it as state and compares with plain accesses, enough for one guest thread at a time) |
| `GuestAtomicAdd`, `And`, `Or`, `Xor`, `Swap`, `SMin`, `SMax`, `UMin`, `UMax`, `GuestCompareSwap` | atomic read-modify-write and compare and swap (FEAT_LSE) |
| `DataMemoryBarrier`, `DataSynchronizationBarrier`, `InstructionSynchronizationBarrier`, `SpeculativeStoreBypassBarrierToVA`, `ToPA`, `ConsumptionOfSpeculativeDataBarrier` | memory order: a fence with its kind, acquire and release |
| `Hint_Yield`, `Hint_WFE`, `Hint_WFI`, `SendEvent`, `SendEventLocal`, `Hint_DGH`, `Hint_CLRBHB` | hints, which a machine gives a meaning (a yield to the scheduler) |
| `FPToFixedJS` | FJCVTZS's JavaScript conversion (a rule around `fcvt-to-int`) |
| `FPRoundIntN` | FRINT32 and FRINT64 (FEAT_FRINTTS): `fround-int` with a range rule |

The others map to core forms (the stubs say which): `mem`, `set-mem`,
`raise`, `branch-to`, `model-has`, `lane-le`, `cls`, `clz`, the FP
primitives of docs/float.md. The rest are features that EL0 on the
Switch 2 does not reach, which nx.sail removes: SPE, BRBE, GCS, TME,
SError, `ProcessorID`.
