# src/isa/f8 — the Fairchild F8

One description of the F8 ([F3850DS], [F8GP77]): the 3850 CPU and the memory chips that hold its address
registers. Each chip set is a model (`model/<name>.lisp`, `XSPE_F8_MODELS`) and an ISA of its own on the one
state `F8`, as Malbolge's models are. Where they differ, a body uses `feature-case`: the model is a constant
of the build.

## The machine

- The 3850 holds A (8 bits), W (SIGN 0, CARRY 1, ZERO 2, OVF 3, ICB 4), the 6-bit ISAR and 64 bytes of
  scratchpad. Bytes 9 to 15 are J, H (10, 11), K (12, 13) and Q (14, 15).
- PC0, PC1 (one level of stack), DC0 and DC1 are not in the CPU. Each memory chip keeps its own copy and
  follows the ROMC signals of the CPU ([F8GP77] 2.5, 2.6).
- 64 KiB of bytes. An address goes high byte first.
- The I/O ports: 0 and 1 are the CPU's own (a latch, wire-ANDed with the pin), 4 to 255 are on other chips.
  `f8-port-in` and `f8-port-out` are call effects. A machine defines `f8-port-input` and `f8-port-output`
  again.

## Models

| Model   | Chip set                                   | DC1 | XDC            |
|---------|--------------------------------------------|-----|----------------|
| `f3851` | 3850 and 3851 PSUs                          | no  | no effect      |
| `f3853` | 3850 and a 3852 DMI or a 3853 SMI           | yes | DC0 <-> DC1    |

[F8GP77] 2.6.2: "since 3851 PSU have no DC1 register, this switch instruction has no effect on 3851 PSU".

## The encodings: typed, not generated

No source gives the opcode table as data. [F3850DS] is a scan with no text layer. The OCR text of
[F8GP77] has wrong digits in its tables ("H'AS'" for H'A8', "OE" for 0E). MAME's F8 core is code, not a
table. So `ops.lisp` is typed from [F3850DS] table 3 (every opcode, its cycles, its status bits, the
"x" of the interrupt column) and checked against [F8GP77] appendix D. Each row is the encoding once:
the decoder, the lengths (`f8-insn-length`), the times and the assembler read it.

## Choices (where the sources leave the result open)

1. The opcodes that no table has (2D, 2E, 2F, A2, A3, B2, B3, and r = 15 in 3r, 4r, 5r, Cr, Dr, Er, Fr):
   `:illegal`, PC0 kept. *Our choice.*
2. OVF and SIGN after AMD and ASD: [F8GP77] says "not significant", [F3850DS] marks them "1/0". Ours:
   OVF of the binary add, SIGN from the result.
3. PK's interrupt privilege: [F8GP77] appendix D marks PK "privileged", [F3850DS] table 3 has no "x" for it.
   Ours: the Guide (no interrupt at the end of PK).
4. IN and OUT with a port below 4: [F8GP77] says "ports 04 through FF only", [F3850DS] says "(0-255)". Ours:
   the port number goes to the machine as it is.
5. A system with both a 3851 PSU and a 3852 or 3853 has two values of DC0 after an XDC ([F8GP77] 2.6.2).
   **Refused**: a model holds one value of each register. A machine with that chip set needs a third model
   that keeps a DC0 for each chip.

Not described: the 3851's timer and interrupt ports, and the 3854 DMA (they are devices of a machine);
the F3870 and F3872 single-chip parts *(unverified: their data sheets are not read)*.

## As a host

- The tiles (`src/isel/f8.lisp`) come from the semantics: symbolic execution (GUEST-WRITES) of each
  instruction, as the 6502's and the CDC 160's tiles do. A tile writes A and nothing else, except W's
  flags (its clobbers). Its operands are A and its fields. Each model has 16 tiles: LR A,KU/KL/QU/QL,
  SR 1/4, SL 1/4, COM, INC, LI, NI, OI, XI, AI, LIS.
- No tile: an instruction that also writes the ISAR, DC0, PC0 or the hold flag (the scratchpad forms,
  LM, ST, the jumps), reads W (LNK, the branches), reads memory, a port or a scratchpad byte through the
  ISAR, or raises.
- The cost of a tile is its clocks ([F3850DS] table 3).
- The pairs (`src/isel/f8.lisp` + `src/isel/pair.lisp`): each model's guest instructions with a result in A, covered by each
  model's tiles (the tree cover and the e-graph). F8-PLAN-CODE gives a plan's tiles in run order, and
  F8-ASSEMBLE gives their bytes.
- **Refused**: a kit binary with `XSPE_HOST=f8`. ctil lowers to C99, no C compiler of the build targets
  the F8, and the recompiler (`src/rec`) needs a code buffer, a register map and trampolines that 64 KiB
  and 64 bytes of scratchpad do not give.

## Files

- `model.lisp`, `model/*.lisp`: the models.
- `state.lisp`: the state, the registers, the memory, the I/O calls.
- `ops.lisp`: the opcode table and `deff8`.
- `sem.lisp`: the semantics.
- `exec.lisp`: per model M: `M-execute`, `M-decode`, `M-step`, `M-run`, `M-reset`, `M-interrupt`.
- `asm.lisp`: an assembler at transpile time, for the tests.

## Tests (tests/isa/f8)

- `f8_sem`: on both models, the worked examples of [F8GP77] chapter 6 and [F3850DS] figure 7, the
  branches of figures 6-1 and 6-2, the ISAR digit, XDC on each chip set, JMP and PI's A, reset, interrupt,
  the opcodes with no row, the lengths and times of the table.
- `f8_prog`, `lower_f8`: our program (a multiply by shifts and adds in a subroutine, a decimal add, XDC),
  evaluated and lowered to C.
- `f8_host`: the tiles of each model, the four pairs (each instruction's plan run as host code from 16
  random states), and our program of five instructions as one expression, covered, assembled and run
  for each value of A.

## Sources

The keys are in docs/refs.md, "Fairchild F8": [F3850DS], [F8GP77].
