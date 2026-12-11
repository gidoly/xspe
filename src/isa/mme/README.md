<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/mme: the Maxwell 3D engine's macro unit

Package `ISA.MME`. The 3D engine of the Switch's GPU runs macros: small
programs that a channel uploads into the engine's macro memory, and that a
method call of 0xE00 and up starts. A macro reads its parameters from the
call's data words and sends method calls back to the 3D engine. This is
the unit as an ISA of its own, a guest of the Switch (`XSPE_GUESTS a64
mme sm53`). `src/isa/sm53` (`m3d.lisp` and `macro-mme.lisp`,
the model gm20b's `:macro`) gives it its code, its parameters and the
engine's registers, through four hooks. The Switch 2's GPU has another
unit (`src/isa/mme2`).

| File | Contents |
|---|---|
| `package.lisp` | `ISA.MME` |
| `state.lisp` | `defisa mme` (32-bit words): R0 to R7 (R0 reads 0), the carry, the method address (method and increment), pc, npc and nnpc with one delay slot, the hooks `mme-fetch`, `mme-param`, `mme-send` and `mme-read` |
| `insn.lisp` | the instructions: the ALU (add, add with carry, subtract, subtract with borrow, xor, or, and, and-not, nand), add immediate, the three bitfield operations, a register read, the branch; the eight result operations |
| `exec.lisp` | the executor and the decoder, `mme-start`, `mme-step` (the exit bit, the delay slots), `mme-run` with a cut at `+mme-steps+`, `mme-pause` and `mme-resume` (`UNVERIFIED`) |

## The machine

* **Words.** The operation in bits 2:0, the result operation in 6:4, the
  exit bit 7, the destination 10:8, the sources A 13:11 and B 16:14, the
  ALU operation 21:17, the bitfield's source bit, size and destination
  bit in 21:17, 26:22 and 31:27, a signed 18-bit immediate in 31:14.
* **Result operations** (0 to 7): a register, a parameter fetch, the
  method address, a send, and their mixes, as ScarletNX's `mme.c` has
  them. A send writes the method address's method and adds the
  increment, in 12 bits.
* **Delay slots.** A branch that is not annulled runs the next word
  first. An exit bit ends the macro after one more word. An exit bit on a
  branch that is taken, or in a delay slot, does not count.
* **Words that are no instruction** (operation 6, and in an mle build the
  ALU operations 4 to 7 and 13 and up) are counted (`*mme-illegal*`), said
  once and skipped. An hle build (the `mme-alu-zero` switch) gives such an
  ALU operation the result 0 with its result operation, as ScarletNX does,
  counted (`*mme-alu-zero*`) and said once.
* **Cut.** A macro that runs `+mme-steps+` (5000000, ScarletNX's
  `MME_STEPS`) instructions stops, counted (`*mme-cut*`) and said once.

## Sources

* [SCARLETNX] `src/nx/gpu/maxwell/mme.c` (the interpreter's `step()`,
  ported from Eden's `src/video_core/macro/macro_interpreter.cpp` and
  `macro.h`, GPL-2.0-or-later).

## Tests (`tests/isa/mme`)

| Test | What |
|---|---|
| `mme_sem` | the decoder, the method address's wrap, the immediate's range and R0, the carry chain, the bitfields' edges, a register read, a branch not taken and parameters past the last, a word that is no instruction: each value worked out by hand |
| `lower_mme` | a macro that branches to itself for ever, with and without a delay slot, cut off after `+mme-steps+` (lowered to C: too many steps for `--eval`) |

`maxwell_engines` (`tests/isa/sm53`) runs whole macros against the
output of ScarletNX's interpreter.
