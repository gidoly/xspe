# ISA.IP2K — Ubicom IP2K (IP2022 / IP2022EXT) 16-bit Network Microcontroller

Guest and host ISA model for the Ubicom IP2022 / IP2022EXT 8-bit data / 16-bit instruction Harvard RISC microcontroller (`ip2022`, `ip2022ext`).

## Roles

- **Guest** — `exec` (executor, decoder, 16-bit BE fetch, skip-latch step/run loop), `asm` (assembler with labels and SPR names)
- **Host** — `enc` (`IP2K-ENC/<INSN>` word encoders + `ip2k-emit`), `cost` (cycle cost units), and `src/isel/ip2k.lisp` (automatic `isel` host tile extractor + SAT-proved `m68k -> IP2K` auto recompiler support)

## Reference Source

- Ubicom *IP2022 Internet Processor Programmer's Reference Manual* (`IP2K-DRM-2022PRM-13`) and GNU Binutils CGEN `cpu/ip2k.cpu` (`GPL-3.0-or-later`).

## Models

| Model | Features | Notes |
|---|---|---|
| `ip2022` | `:ip2022` | Full 84-instruction IP2022 instruction set |
| `ip2022ext` | `:ip2022 :ip2022ext` | Extended IP2022 configuration |

## Key Architectural Rules

- **16-bit instructions, 8-bit W & File Registers.** `W` (`0x0A`) and `STATUS` (`0x0B`: `C`, `DC`, `Z`, `BO`, `WD`, `PA2:PA0`) live cleanly in `defregs ip2k` and alias their SPR slots.
- **Active-low borrow on `SUB`/`SUBC`/`CMP`.** Carry `C` is set (`1`) when no borrow occurs (`fr >= W` / `lit8 >= W`) and cleared (`0`) on borrow; `SUBC` subtracts `W + (1 - C)`.
- **16-bit pointer carry (`LregCheck`).** Modifying `IPL` (`0x05`), `SPL` (`0x07`), `DPL` (`0x0D`), or `ADDRL` (`0x11`) carries/borrows into the paired `*H` byte (`-1`).
- **Skip latch.** Conditional skip instructions (`SB`, `SNB`, `CSE`, `CSNE`, `INCSZ`, `DECSZ`, `INCSNZ`, `DECSNZ`) set `skip`, causing the next 16-bit instruction word to be skipped.
- **Independent stacks.** A 16-level hardware stack handles `CALL`/`RET`/`RETW`/`RETNP`/`RETI`, separate from the `SPH/SPL`-addressed SRAM stack (`PUSH`/`POP`).

## Tests & Auto Recompiler

- `tests/isa/ip2k/sem.lisp`, `prog.lisp`, and `m68k_recomp.lisp` (verifying `ctil --eval`, `ctil --emit` + Clang C99, and `m68k -> IP2K` auto recompiler SAT proofs + execution parity).
