# src/isa/pdp11: the DEC PDP-11 family

Package `ISA.PDP11`. One description of the PDP-11 CPUs. Each CPU model
is a `defmodel` (`model/<name>.lisp`) and its own ISA on the one state
(`pdp11`), as for the 680x0 and the SuperH. The build loads the models of
`XSPE_PDP11_MODELS` (all by default). A model's differences are
`prop-case`, `feature-case` and `model-case` forms, which ctil resolves
when it transpiles.

Each variant sold is a model of its own, as for the 680x0 (the
maintainer chose this):

| Model | Modes | MMU | Stack limit | JMP R vector | FP | Table (binutils sets) |
|---|---|---|---|---|---|---|
| lsi11 | kernel only | - | - | 4 | - | basic leis mxps |
| lsi11kev | kernel only | - | - | 4 | FIS (KEV11) | basic leis mxps eis fis |
| pdp1134 | kernel, user | KT11-D, 18 bits | fixed 400 | 4 | - | basic leis eis mxps |
| pdp1134f | kernel, user | KT11-D, 18 bits | fixed 400 | 4 | FP11-A | + fpp |
| pdp1144c | kernel, super, user | KD11-Z, 22 bits | fixed 400 | 10 | FP11-F | basic leis csm eis mfpt mxps spl fpp cis |
| pdp1145 | kernel, super, user | KT11-C, 18 bits | register | 10 | - | basic leis eis spl |
| pdp1145f | kernel, super, user | KT11-C, 18 bits | register | 10 | FP11-B | + fpp |
| pdp1160 | kernel, user | KT11-D, 18 bits | fixed 400 | 10 | FP11-E | basic leis eis mxps fpp ucode |
| pdp1170 | kernel, super, user | KT11-C, 22 bits | register | 10 | - | basic leis eis spl |
| pdp1170f | kernel, super, user | KT11-C, 22 bits | register | 10 | FP11-C | + fpp |
| j11 | kernel, super, user | KDJ11, 22 bits | fixed 400 | 10 | FP11 (microcode) | basic leis csm eis mfpt mproc mxps spl fpp |

The J-11 has the FP11 set in its microcode [PDP11AH] 6; the FPJ11 only
makes it faster, so it is one model.

The model sets and register masks are [SIMH]'s (docs/refs.md); each is
named in `model.lisp`.

## Files

| File | Contents |
|---|---|
| `package.lisp`, `model.lisp`, `model/*.lisp` | the package, the model properties, the models |
| `state.lisp` | R0-R7 (R6 SP, R7 PC), the register sets, the stack pointers of each mode, PSW, MMR0-3, PAR/PDR, AC0-AC5, FPS; exceptions; the access macros |
| `defpdp11.lisp`, `gen/opcodes.lisp` | the encodings (generated from binutils by `tools/isagen/pdp11.lisp`), `defpdp11` |
| `mmu.lisp` | relocation (KT11, 18 and 22 bits), the access control, the processor registers in the I/O page, word and byte access, the odd address |
| `ea.lisp` | the eight addressing modes and the PC's modes, MMR1 |
| `alu.lisp` | the double and single operand instructions |
| `eis.lisp` | MUL, DIV, ASH, ASHC |
| `flow.lisp` | branches, SOB, JMP, JSR, RTS, MARK, the traps, RTI/RTT, HALT, WAIT, RESET, SPL, MFPT, the condition code operators, MTPS/MFPS, MFPx/MTPx, CSM, TSTSET, WRTLCK |
| `fpp.lisp` | the FIS (KEV11) and FP11 floating point processors (F and D formats via `src/core/decflt.lisp`) |
| `cis.lisp` | the Commercial Instruction Set (52 opcodes: `L2Dr`/`L3Dr`, character string and numeric/packed decimal register and inline forms) and PDP-11/60 microcode instructions (`LDUB`, `MED`, `XFC`) |
| `exc.lisp` | the trap requests in priority order, the vectors, the entry, interrupts |
| `exec.lisp` | the guest role: executor, decoder, step, run, start (`define-pdp11-cpu`) |
| `asm.lisp` | `pdp11-assemble`: words from the same encodings, for tests |
| `enc.lisp` | the host role's encoders: `pdp11-enc/NAME`, `pdp11-enc-spec`, `pdp11-emit16` |
| `cost.lisp` | each model's instruction times: [PDP11PH] Appendix B (11/34A, 11/70), [LSI11PH], [PDP1145H], [KDJ11AUG] |

## Instruction selection

ss and dd are operand specifiers (`defspecifiers` in state.lisp, core
isa.lisp): the mode in bits 5-3, the register in bits 2-0. `with-operand`
(ea.lisp) reads mode 0 as the field's register, `(reg-n dd)`, so isel
(src/isel/guest.lisp) takes such a field as a register field where the
mode is 0, with the guards `(< dd 8)` and `(/= dd 7)` (R7 is the PC).
r is declared a specifier with no mode bits, for its `(/= r 7)`. The
maintainer chose this field kind in the generic isel (option 1), so
that the VAX's specifiers can use it later. src/isel/p11.lisp is the
host layer; `src/isel/pair.lisp` drives the pairs (`isel_p11`).

## State and the step

R7 is the PC: the `defcontrol` place `npc`, as A32's R15. `reg-n` and
`set-reg-n` read and write R0-R7; slot 7 of the register file is unused,
and a write of R7 is a branch. The step follows [SIMH]'s loop: serve a
trap request or an interrupt, else fetch, step R7 and execute. A raise
becomes a trap request served before the next instruction.

Aborts are precise (the maintainer chose the kit's rule): the step backs
out the register changes of the addressing modes (`undo`, in MMR1's
form) and sets R7 back to the instruction, so the trap pushes the
instruction's address. MMR1 and MMR2 still record what the hardware
records. The processor itself leaves the registers stepped ([PDP11AH]
Appendix B items 28-30).

The I/O page: the processor's registers (PSW, stack limit, PIRQ,
MMR0-3, the PARs and PDRs) are described; every other I/O page address
is refused (`+refused-iopage+`) until a machine describes its bus.

CSM follows [PDP11AH] Table 5-1 (the maintainer chose the handbook).

## Remaining limits

All 200 PDP-11 opcodes in GNU binutils (`basic`, `leis`, `eis`, `fis`,
`fpp`, `csm`, `mfpt`, `mproc`, `mxps`, `spl`, `cis`, `ucode`) have full
guest semantics (zero undescribed opcodes across all 11 models). Remaining
limits:

- Timing tables (`cost.lisp`): the J-11's HALT, RESET and WAIT are "TBD" in
  [KDJ11AUG]; the 11/45's times are the core memory column; `pdp1144c` and
  `pdp1160` have no CPU timing tables entered yet; FP11 and FIS rows are
  F-mode register-baseline estimates pending direct table verification.
- The host role covers the register forms only (mode 0 of ss and dd):
  an operand in memory goes through M-OPERAND, which symexec does not
  see into. The condition codes are not covered (as the 680x0's CCR).
  A host register allocator must not give R6 or R7 to a tile (no tile
  says so yet).
- Instructions that read C (ADC, SBC, ROL, ROR) and those with two
  results (MUL, DIV, ASHC) are no tiles.
