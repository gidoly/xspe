# TI PRU (`src/isa/pru`, package `ISA.PRU`)

Guest and single-ISA host description of the TI PRU-ICSS (Programmable
Real-Time Unit, Rev 3 `pruv3`) 32-bit fixed-width little-endian RISC processor.

## Model

* `pruv3` (`src/isa/pru/model/pruv3.lisp`): 32-bit little-endian PRU Rev 3 core
  with 32 general-purpose 32-bit registers (`r0`–`r31`, ABI aliases `sp`=`r2`,
  `ra`=`r3`, `fp`=`r4`) with sub-register byte (`.b0`–`.b3`) and halfword
  (`.w0`–`.w2`) slices, 1-bit `carry` flag, 32-entry constant table (`c0`–`c31`),
  scratchpad XFR banks (`10`–`12`, `fill`/`zero`, MAC `wba=0`), and hardware
  `loop`/`iloop` registers.

## Instruction coverage

* **Format 1 ALU (`alu.lisp`)**: `add`, `adc`, `sub`, `suc`, `lsl`, `lsr`,
  `rsb`, `rsc`, `and`, `or`, `xor`, `not`, `min`, `max`, `clr`, `set` (both
  full 32-bit register tiles and arbitrary `.b0..b3`/`.w0..w2` register slice
  forms), plus Format 2 `ldi` / `ldi32` and `lmbd`.
* **Format 6 & Format 2 Memory (`mem.lisp`)**: `lbbo`/`sbbo` (with 32-bit
  word `lbbo4i`/`sbbo4i` tiles and arbitrary byte bursts via literal or `r0.b*`),
  `lbco`/`sbco` (constant table `c0`–`c31`), `mvib`/`mviw`/`mvid`, and
  `xin`/`xout`/`xchg` (`fill`/`zero`/scratchpad/MAC).
* **Control flow (`flow.lisp`)**: `jmp`/`jmpi`, `jal`/`jali` (`call`/`ret`),
  Format 4 quick branches (`qba`, `qbeq`, `qbne`, `qbgt`, `qbge`, `qblt`,
  `qble`), Format 5 bit-test branches (`qbbs`, `qbbc`), hardware `loop`/`iloop`,
  `halt`, and `slp`.

## Host role

`src/isel/pru.lisp` automatically extracts PRU host tiles directly from
`defpru` semantics via `insn-host` / `insn-tiles` (zero per-pair rules) and
prices them through `pru-insn-cost-units` (`core:cost`).
