# src/isa/saturn — the HP Saturn

The CPU of the HP 48 (and of the HP 28, HP 18C and HP 71B), from HP's own assembler manual [SASM]. A
4-bit CPU: 64-bit working registers A B C D and scratch registers R0 to R4 of 16 nibbles each, 20-bit data
pointers D0 and D1, a 4-bit pointer P, a 20-bit pc over a nibble address space, a return stack of 8
levels, 16 status bits ST (12 of them visible to C=ST), the hardware status HST (XM SB SR MP), and a
decimal or hexadecimal mode for the arithmetic.

## Files

| File | What |
|------|------|
| `state.lisp` | the state, the registers, the exceptions, memory (one nibble at each address), the return stack, the bus hooks |
| `field.lisp` | the fields P WP XS X S M B W A ([SASM] 2.3, 6.3) and the nibble-serial add, subtract and shifts |
| `sem.lisp` | the meaning of each code, read from its HP mnemonic once, at transpile time |
| `gen/opcodes.lisp` | the codes, generated from [SASM] chapter 9 by `tools/isagen/saturn.lisp` |
| `exec.lisp` | per model: the decoder, the length, the step, the run, the interrupt, the wake |
| `enc.lisp` | the host role: per model the run-time encoders (M-enc/NAME), from the same encodings |
| `cost.lisp` | the host role: the prices, from core's generic CPU model ([SASM] gives no cycles) |
| `model.lisp`, `model/` | the models |

## The encodings: generated

`tools/isagen/saturn.lisp` reads [SASM] chapter 9, "Alphabetic Mnemonic List", and chapter 6's level
marks. Each code becomes an encoding of 8 nibbles, the first nibble in the low bits, with the fields of
the code (`f`, `a`, `b`, `m`, `n`/`h`, `c`, `y`) as named fields. A code that another code covers
(`RTNC` is `GOC` with yy = 00, `NOP3` is `HS=0` with n = 0) is an alias of the other code. The
generator keeps 420 codes from 535 rows. `XSPE_REGEN=ON` checks that the committed file is what the
generator makes (`saturn_regen`, `saturn_regen_ecl`).

## The semantics: by hand, from the mnemonic

No table gives the semantics, so `sem.lisp` reads HP's register algebra (`A=A+B`, `?C#D`, `ASRB.F`,
`DAT1=C`) into core's forms. Each rule quotes [SASM] chapter 6. One rule serves every code of its
form, and no body is written for one code. A mnemonic that no rule reads stops the build.

## Models

| Model | Level of [SASM] 6 | CPUs ([SATG]) |
|-------|-------------------|---------------|
| `lr2` | 2 (the "**" codes) | 1LR2, and the 1LT8 of the HP 48SX, 48G and 28S *(unverified: the same codes as the 1LR2)* |
| `lk7` | 1 (`PC=(A)`, `RSI`) | 1LK7: the HP 28C, HP 18C and later HP 71B |
| `lf2` | 0 | 1LF2: the first HP 71B |

`XSPE_SATURN_MODELS` chooses the models of a build. The first is the build's own.

## As a host

The Saturn is a guest and a host of one description (docs/isa.md, "As a host").

- `enc.lisp` makes the encoders from `gen/opcodes.lisp`. They refuse a field that is too wide.
  `tests/isa/saturn/prog.lisp` writes our program with them and runs it on each model: the code is the
  assembler's, and the result is the same.
- `src/isel/hps.lisp` makes the tiles from the semantics: each instruction that writes one working
  register and nothing else. The registers A to D are fixed by the opcode, so each is an operand kind.
  `src/isel/hps.lisp` + `src/isel/pair.lisp` covers each model with itself and the HP 71's code with the HP 48's CPU, and
  verifies each plan on random state (`isel_hps`).
- The arithmetic writes the Carry too, and the P and WP fields read P. These are not tiles yet.
- No recompiler and no pair with a guest of a machine: the Saturn is no `XSPE_HOST` yet.

## Open choices

These are choices that [SASM] does not settle. The commit body lists them with options.

- Memory has one nibble at each byte address of core's memory.
- A decimal operation on a digit above 9 uses the binary sum and the decimal carry rule, as [MAME-SAT] does.
- `r=r+CON` and `r=r-CON` on P, WP, XS or S give an undefined result: [SASM] chapter 10 says that they
  "fail" on the 1LR2. The level-0 and level-1 CPUs have the same result here, until a source tells.
- A ninth push drops the oldest return address, and a pop of an empty stack gives 0 ([MAME-SAT]).

## Refused or not described

- The bus: `CONFIG`, `UNCNFG`, `RESET`, `BUSCB`, `BUSCC`, `BUSCD`, `RSI`, `SREQ?`, `C=ID`, `A=IN`,
  `C=IN` and `OUT=` call hooks (`sat-cmd`, `sat-in`, `sat-out`, `sat-id`, `sat-sreq`). A machine gives
  them their meaning. No machine is here yet.
- Cycle counts: [SASM] does not give them.
