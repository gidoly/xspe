# FTDI FT32 (`src/isa/ft32`, package `ISA.FT32`)

Guest and single-ISA host description of the FTDI FT32 32-bit fixed-width
little-endian Harvard RISC processor (FT90x / FT93x MCU family, model `ft32a`).

## Model

* `ft32a` (`src/isa/ft32/model/ft32a.lisp`): 32-bit little-endian FT32A core
  with 32 general-purpose 32-bit registers (`$r0`–`$r28`, `$fp`=`$r29`,
  `$cc`=`$r30`, `$sp`=`$r31`), 7-bit condition flags in `$cc` (`Z`, `C`, `V`,
  `S`, `GE`, `G`, `A`), hardware stack/frame links, and FFU arithmetic/string
  units.

## Instruction coverage

* **ALU, compare & bitfield (`alu.lisp`)**: `add`, `sub`, `and`, `or`, `xor`,
  `xnor`, `ashl`, `lshr`, `ashr`, `ror`, `ldl`, `bins`, `bexts`, `bextu`,
  `flip` (both register and signed 10-bit immediate forms), `cmp`, `tst`,
  `btst`, `addcc` (8/16/32-bit widths), `ldk`, plus FFU `mul`, `muluh`,
  `div`, `udiv`, `mod`, `umod`.
* **Memory, stack & FFU string/block (`mem.lisp`)**: `ldi.{b,s,l}`,
  `sti.{b,s,l}`, `lda.{b,s,l}`, `sta.{b,s,l}`, `lpm.{b,s,l}`, `lpmi.{b,s,l}`,
  `exa.{b,s,l}`, `exi.{b,s,l}`, `push`, `pop`, `link`, `unlink`, `memcpy`,
  `memset`, `strlen`, `strcmp`, `stpcpy`, and `streamout`/`streamouti`.
* **Control flow (`flow.lisp`)**: `toc` (`jmp`, `jmpc`, `call`, `callc`),
  `toci` (`jmpi`, `jmpic`, `calli`, `callic`), `return`, `reti`, and `halt`.

## Host role

`src/isel/ft32.lisp` automatically extracts FT32 host tiles directly from
`defft32` semantics via `insn-host` / `insn-tiles` (no per-pair hand-written
rules) and prices them through `ft32-insn-cost-units` (`core:cost`).
