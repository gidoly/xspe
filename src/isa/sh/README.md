# src/isa/sh: the Hitachi/Renesas SuperH family

Package `ISA.SH`. One description of the SuperH CPUs. Each CPU model is a
`defmodel` (`model/<name>.lisp`) and its own ISA on the one state (`sh`),
as for the 680x0. The build loads the models of `XSPE_SH_MODELS` (all by
default). A model's differences are `prop-case`, `feature-case` and
`model-case` forms, which ctil resolves when it transpiles.

| Model | Level | Byte order | Chips | FPU | MMU |
|---|---|---|---|---|---|
| sh1 | 1 | big | SH7032 class | - | - |
| sh2 | 2 | big | SH7604 (the Saturn's two CPUs) | - | - |
| sh3 | 3 | big | SH7708/SH7709 class | - | 128-entry 4-way TLB |
| sh4 | 4 | little | SH7750/SH7091 (the Dreamcast's) | single and double | UTLB, store queues |

The levels: 1 and 2 have one register bank, the vector table exceptions
and the SR and PC stack frame. 3 and 4 add the second bank of R0-R7, SSR,
SPC, user and privileged mode, EXPEVT/INTEVT and the VBR offsets, the
address spaces P0-P4 and the MMU. The SH-3 is bi-endian: the model takes
big-endian; a little-endian SH-3 is a second model file.

This description is of the CPU only: the instructions, the registers,
delay slots, exception and interrupt entry, reset. The machine supplies
the rest (see "The boundary").

## Files

| File | Contents |
|---|---|
| `package.lisp`, `model.lisp`, `model/*.lisp` | the package, the model properties, the models |
| `state.lisp` | the registers (R0-R15 and the second bank, SR, GBR, VBR, MACH/MACL, PR ...), exceptions, memory and its byte order, the address masks |
| `defsh.lisp`, `gen/opcodes.lisp` | the encodings (generated from binutils by `tools/isagen/sh.lisp`), `defsh` and its guards (delay slot, privilege) |
| `alu.lisp` | arithmetic, logic, compare, shifts, multiply, MAC, DIV0/DIV1 |
| `move.lisp` | MOV in every addressing mode, MOVA, the cache hints |
| `flow.lisp` | the branches (delayed and not), RTE, TRAPA, SLEEP, LDC/STC/LDS/STS |
| `fpu.lisp` | the SH-4 FPU: FPSCR and the banks, FMOV and pairs, the IEEE operations on core's primitives, FIPR/FTRV/FSCA/FSRRA bit for bit from MAME |
| `mmu.lisp` | level 3 and 4 accesses: P0-P4, the UTLB, the CCN registers, the store queues and PREF, the operand cache RAM, LDTLB |
| `exc.lisp` | exception and interrupt entry per level, reset |
| `exec.lisp` | the guest role: executor, decoder, fetch, step, run (`define-sh-cpu`) |
| `asm.lisp` | `sh-assemble`: words from the same encodings, for tests |
| `enc.lisp`, `cost.lisp` | the host role: `sh-enc/NAME` encoders and `sh-emit16`; each model's cycles |

## Use

`(<model>-start cpu pc sp)` starts a test program; `(<model>-reset cpu)`
is the processor's power-on reset (level 1 and 2: the PC and R15 from
vectors 0 and 1). `(<model>-step cpu)` and `(<model>-run cpu n)` run it.
The machine asserts an interrupt with `sh-irq` (its level, 1-15) and
`sh-ivec` (level 1 and 2: the vector number; level 3 and 4: the INTEVT
code), or an NMI with `sh-nmi`. `sh-stop` is 0 running, 1 waiting after
SLEEP, 3 refused (`sh-refused` names why).

Delay slots: a delayed branch writes the PC after next (core's
`branch-to`), so the next instruction runs in its slot. BT and BF have no
slot (core's `branch-now`). "PC" in an operand (MOV.L @(disp,PC), BRAF,
the branch targets) is the instruction's address + 4, the branch's
target + 2 in a delay slot (`op-pc`, state.lisp). An interrupt is not
accepted between a delayed branch and its slot.

## The boundary

The CPU core only. These are the machine's, outside this description:

- the SH7604's on-chip modules (Saturn): the INTC (it gives the vector
  number of an interrupt), the DMAC, the FRT, the WDT, the SCI, the
  division unit (DVSR/DVDNT), the BSC, the cache controller (CCR) and its
  address areas (the cache-through, purge, address and data arrays);
- the SH7750's on-chip modules (Dreamcast): the INTC and its IRL decoding
  (it gives the INTEVT code of an interrupt), the TMU, the RTC, the DMAC,
  the SCIF and SCI, the BSC, the CPG, the UBC (BASRA and BASRB), the
  H-UDI: their registers in P4 go to the bus at their full address;
- the level 3 and 4 bus: it sees the 29-bit physical address of P0-P3 and
  the full address of P4 outside the CCN registers, the store queues and
  the TLB arrays;
- the bus behind the address mask (level 1 and 2: an address below
  `#x40000000` is masked with `#xC7FFFFFF`, as the SH7604 and SH7032 see it
  [MAME]; above it the full address goes to the bus, where the machine
  maps the on-chip modules).

## As a host

The SuperH is also a host for isel. The parts:

- Encoders: `enc.lisp` makes `sh-enc/NAME` from the encodings of
  `gen/opcodes.lisp`; `sh-emit16` writes a word in a model's byte order.
- Prices: `cost.lisp` gives each model's cycles per instruction, the
  timing of [MAME] (one cycle each, the extras of its functions; a
  conditional branch's taken extra named). Gap: the SH-4's dual issue
  and latencies ([SH4SM] 8) are not described.
- Tiles: `src/isel/sh.lisp` takes each instruction's one write from its
  semantics (`symexec`); the SR bits it also writes (T, Q, M) are a
  clobber (`:clobbers (:sr)`).
- The pair SuperH -> SuperH: `src/isel/sh.lisp` + generic solver (`src/isel/pair.lisp`), test `isel_sh` (the
  SH-2 on itself, the SH-1 on the SH-2, the SH-4 on itself).

Gaps: an instruction that reads T (ADDC, ROTCL, MOVT) or writes only T is
no tile; the guest's T is not covered. On the SH-3 and SH-4 a load or store
goes through the MMU's functions, which symexec cannot see into: no memory
tiles there. A pair of different byte orders covers no store. There is no
SuperH recompiler (`src/rec`) back end, and no `XSPE_HOST=sh` build yet.

## HLE and LLE

`XSPE_MODE` selects with `build-case`. The LLE build alone has:

- the address error of a misaligned access (word or longword) and of an
  odd PC (`align-check`, state.lisp);
- the cause and flag fields of the SH-4's IEEE operations (FADD ...
  FSQRT, FLOAT, FTRC, FCNVxx, FCMP) when FPSCR.Enable is 0: the HLE
  build skips them unless an enable bit is set (fpu.lisp);
- the manual reset that an exception with SR.BL = 1, or a TLB multiple
  hit, makes (exc.lisp): the HLE build refuses it (`+refused-blocked+`).

## Not described yet (named)

- the SH-2E, SH2-DSP, SH-2A, SH-3E, SH3-DSP, SH-4A, SH4AL-DSP (binutils'
  other architecture sets): no model;
- the SH-2's cache: the cache-through and purge areas are the machine's
  bus (see "The boundary");
- the SH-4's ITLB as its own table (a fetch translates through the
  UTLB) and MMUCR.URC's advance on each UTLB access (LDTLB writes the
  entry URC names, which software sets);
- the caches of level 3 and 4: OCBI, OCBP, OCBWB do nothing, MOVCA.L is
  a store, the cache arrays read 0 (the operand cache RAM mode is
  described);
- a bus interface: an access goes to core's flat memory (defmem) in the
  model's byte order; a machine that needs the data lines of a byte or
  word store on its bus (as `mips-bus-write8/16`, src/isa/mips README "A
  machine's bus") adds that interface first. What the SH-2 and SH-4 drive
  for a narrow store is not described yet;
- the user break controller and the debug registers (DBR is a register
  only).

## Regenerating gen/

`cmake -DXSPE_REGEN=ON` builds `tools/isagen/sh.lisp` with binutils (cmake/deps.cmake)
and the test `sh_regen`; `ninja sh-regen` rewrites `gen/opcodes.lisp`.

## Tests

`tests/isa/sh`: `sh_sem` (hand-worked values per model), `sh_enc` (every
table encoding of every model, every 16-bit word, hand-checked words),
`sh_mmu` (level 3 and 4 memory), `sh_fpu` and `sh_fpuprog`/`lower_sh_fpu` (the SH-4 FPU; the
vectors of FIPR, FTRV, FSCA, FSRRA come from `fpuref/fpuref.cpp` over MAME's sh4fpu.cpp), `sh_prog` and `lower_sh` (a program evaluated and lowered to C).
