# ISA.IQ2000 — Vitesse IQ2000 / IQ10 32-bit Network Processor

Guest and host ISA model for the Vitesse Semiconductor IQ2000 and IQ10 32-bit
big-endian MIPS-derived RISC network processor cores (`iq2000`, `iq10`).

## Roles

- **Guest** — `exec` (executor, decoder, fetch, delay-slot step/run loop), `asm` (assembler with aliases and label resolution)
- **Host** — `enc` (`IQ2000-ENC/<INSN>` word encoders and 32-bit BE byte emitter), `cost` (instruction cycle cost units)

## Reference Source

- GNU Binutils CGEN specifications: `cpu/iq2000.cpu`, `cpu/iq2000m.cpu`, and `cpu/iq10.cpu` (**GPL-3.0-or-later**).

## Models

| Model | Features | Notes |
|---|---|---|
| `iq2000` | `:iq2000` | IQ2000 base + `iq2000m.cpu` (`andoui`/`orui`/`mrgb`/`ldw`/`sdw`/`j`/`jal`/`bmb`/`bgtz`/`blez`/COP ops) |
| `iq10` | `:iq10` | IQ10 base + `iq10.cpu` (`-q10` encodings, `bbil`/`bbinvl`/`bmbl`/`bri`/`brv`/`bctx`, COP2/COP3 CAM/CM ops) |

## File Map

| File | Purpose |
|---|---|
| `model/iq2000.lisp`, `model/iq10.lisp` | Model & ISA declarations (`:width 32 :endian :big`) |
| `state.lisp` | 32×32-bit GPR file (`r0` wired to `0`), `pc`/`npc`/`nnpc`, `nullify`, memory, exceptions |
| `defiq.lisp` | `DEFIQ` macro and 32-bit MSB-first CGEN encoding formatter |
| `alu.lisp` | Arithmetic, logic, shift, compare, `ado16`, `ram`, `mrgb`, `andoui`, `orui`, `lui` |
| `ldst.lisp` | Big-endian byte/halfword/word/double-word loads and stores |
| `flow.lisp` | Delay-slot branches, likely branches, byte-match (`bmb*`), bit-test (`bbi*`/`bbv*`), jumps, `syscall`, `break` |
| `cop.lisp` | Coprocessor, DMA, and CAM `unimp`/yield instruction encodings per CGEN |
| `exec.lisp` | Decision-tree executor, decoder, delay-slot + nullify pipeline `iq2000-step` |
| `asm.lisp` | Guest assembler supporting aliases (`zero`, `sp`, `ra`, `r0`–`r31`), labels, and `.word` |
| `enc.lisp` | Host encoder generator and `iq2000-emit` |
| `cost.lisp` | Host cycle-cost estimator |

## Tests

Semantic and lowered C99 parity tests live in `tests/isa/iq2000/` with goldens in `tests/golden/{iq2000_sem,iq2000_prog,lower_iq2000,iq2000_prog_iq10,lower_iq2000_iq10}.out`.
